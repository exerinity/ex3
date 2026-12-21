package com.exerinity.ex3.commands.media

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.services.HttpJson
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData, SubcommandData}
import net.dv8tion.jda.api.utils.data.{DataArray, DataObject}

import java.awt.Color
import java.net.URLEncoder
import java.nio.charset.StandardCharsets
import scala.util.matching.Regex

object BlueskyCommand extends SlashCommand:

  def name: String = "bluesky"

  private val handlePattern: Regex = """^([a-zA-Z0-9-]+\.)+[a-zA-Z]{2,}$""".r

  private val jwtLifetimeMs = 60L * 60L * 1000L

  @volatile private var cachedJwt: Option[(String, Long)] = None

  def data =
    Commands
      .slash(name, "🟪 MEDIA: green grass")
      .addSubcommands(
        new SubcommandData("profile", "🟪 MEDIA: get info on a Bluesky profile").addOptions(
          OptionData(OptionType.STRING, "handle", "the Bluesky user handle (e.g., exerinity.com or jay.bsky.team)", true)
        ),
        new SubcommandData("search", "🟪 MEDIA: search for posts on Bluesky").addOptions(
          OptionData(OptionType.STRING, "query", "the search term", true)
        )
      )

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    (ctx.config.blueskyIdentifier, ctx.config.blueskyPassword) match
      case (None, _) | (_, None) =>
        event.replyEmbeds(red("Bluesky credentials are not configured :x:")).queue()
      case (Some(id), Some(pw)) =>
        event.deferReply().queue(
          _ =>
            ensureSession(id, pw) match
              case None =>
                event.getHook.editOriginalEmbeds(red("Failed to log in to Bluesky :no_entry:")).queue()
              case Some(jwt) =>
                event.getSubcommandName match
                  case "profile" => handleProfile(event, jwt)
                  case "search"  => handleSearch(event, jwt)
                  case _         => ()
          ,
          _.printStackTrace()
        )

  private def ensureSession(identifier: String, password: String): Option[String] =
    val now = System.currentTimeMillis()
    cachedJwt.filter((_, at) => now - at < jwtLifetimeMs).map(_._1).orElse:
      val body = DataObject.empty.put("identifier", identifier).put("password", password).toString
      val resp = HttpJson.postJsonWithResponse(
        "https://bsky.social/xrpc/com.atproto.server.createSession",
        body
      )
      if resp.statusCode() >= 300 then None
      else
        val token = DataObject.fromJson(resp.body()).getString("accessJwt", null)
        if token == null || token.isEmpty then None
        else
          cachedJwt = Some((token, now))
          Some(token)

  private def authHeader(jwt: String): Map[String, String] =
    Map("Authorization" -> s"Bearer $jwt")

  private def handleProfile(event: SlashCommandInteractionEvent, jwt: String): Unit =
    var handle = event.getOption("handle").getAsString.replaceAll("^@", "")
    if !handlePattern.matches(handle) then
      event.getHook.editOriginalEmbeds(red("That handle is invalid :x:")).queue()
      return
    try
      val resolveResp = HttpJson.get(
        s"https://bsky.social/xrpc/com.atproto.identity.resolveHandle?handle=${enc(handle)}",
        headers = authHeader(jwt)
      )
      if resolveResp.statusCode() >= 300 then throw new RuntimeException("resolve")
      val did = DataObject.fromJson(resolveResp.body()).getString("did")
      val profileResp = HttpJson.get(
        s"https://bsky.social/xrpc/app.bsky.actor.getProfile?actor=${enc(did)}",
        headers = authHeader(jwt)
      )
      if profileResp.statusCode() >= 300 then throw new RuntimeException("profile")
      val profile = DataObject.fromJson(profileResp.body())
      val display = optStr(profile, "displayName").getOrElse(handle)
      val embed = EmbedBuilder()
        .setColor(ExerinityCorpus.Accent)
        .setTitle(display)
        .setUrl(s"https://bsky.app/profile/$handle")
        .setDescription(optStr(profile, "description").getOrElse("No description"))
      optStr(profile, "avatar").foreach(embed.setThumbnail)
      optStr(profile, "banner").foreach(embed.setImage)
      embed.addField("Followers", profile.getInt("followersCount", 0).toString, true)
      embed.addField("Following", profile.getInt("followsCount", 0).toString, true)
      embed.addField("Posts", profile.getInt("postsCount", 0).toString, true)
      val feedResp = HttpJson.get(
        s"https://bsky.social/xrpc/app.bsky.feed.getAuthorFeed?actor=${enc(did)}&limit=5",
        headers = authHeader(jwt)
      )
      if feedResp.statusCode() == 200 then
        val feed = DataObject.fromJson(feedResp.body()).getArray("feed")
        if feed != null && !feed.isEmpty then
          val posts = (0 until feed.length()).map { i =>
            val post = feed.getObject(i).getObject("post")
            formatPostLine(post, handle)
          }
          embed.addField("Recent posts", posts.mkString("\n"), false)
      event.getHook.editOriginalEmbeds(embed.build()).queue()
    catch
      case _: Throwable =>
        event.getHook.editOriginalEmbeds(red("Error fetching data :x:")).queue()

  private def handleSearch(event: SlashCommandInteractionEvent, jwt: String): Unit =
    val query = event.getOption("query").getAsString
    try
      val resp = HttpJson.get(
        s"https://bsky.social/xrpc/app.bsky.feed.searchPosts?q=${enc(query)}&limit=5",
        headers = authHeader(jwt)
      )
      if resp.statusCode() >= 300 then throw new RuntimeException("search")
      val posts = DataObject.fromJson(resp.body()).getArray("posts")
      val desc =
        if posts == null || posts.isEmpty then "No posts"
        else
          (0 until posts.length()).map { i =>
            val p = posts.getObject(i)
            val author = p.getObject("author")
            val authorHandle = author.getString("handle", "?")
            val authorName = optStr(author, "displayName").getOrElse(authorHandle)
            val line = formatPostLine(p, authorHandle)
            s"$line - by [$authorName](https://bsky.app/profile/$authorHandle)"
          }.mkString("\n")
      val embed = EmbedBuilder().setColor(ExerinityCorpus.Accent).setTitle(s""""$query"""").setDescription(desc).build()
      event.getHook.editOriginalEmbeds(embed).queue()
    catch
      case _: Throwable =>
        event.getHook.editOriginalEmbeds(red("Error loading posts :x:")).queue()

  private def formatPostLine(post: DataObject, profileHandle: String): String =
    val uri = post.getString("uri", "")
    val postId = uri.split("/").lastOption.getOrElse("?")
    val record = post.getObject("record")
    val text = optStr(record, "text").map(_.trim).filter(_.nonEmpty).getOrElse("(No Text)")
    val truncated = if text.length > 150 then text.take(150) + "..." else text
    val created = optStr(record, "createdAt").flatMap(parseIsoInstant).getOrElse(0L)
    val ts = if created > 0 then s" <t:$created:R>" else ""
    s"[$truncated](https://bsky.app/profile/$profileHandle/post/$postId)$ts"

  private def parseIsoInstant(iso: String): Option[Long] =
    try Some(java.time.Instant.parse(iso).getEpochSecond)
    catch case _: Throwable => None

  private def enc(s: String): String = URLEncoder.encode(s, StandardCharsets.UTF_8)

  private def optStr(o: DataObject, key: String): Option[String] =
    if o.isNull(key) then None
    else Option(o.getString(key, null)).filter(_.nonEmpty)

  private def red(text: String) = EmbedBuilder().setColor(Color.RED).setDescription(text).build()
