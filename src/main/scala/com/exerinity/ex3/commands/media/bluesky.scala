package com.exerinity.ex3.commands.media

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.corpus.GuardCorpus.with_credentials
import com.exerinity.ex3.corpus.ReplyCorpus.{defer, fail}
import com.exerinity.ex3.corpus.TextCorpus.clip
import com.exerinity.ex3.services.{HttpJson, Json, TimedCache, UrlCodec}
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData, SubcommandData}
import net.dv8tion.jda.api.utils.data.DataObject

import scala.util.matching.Regex

object BlueskyCommand extends SlashCommand:

  def name: String = "bluesky"

  private val handlePattern: Regex = """^([a-zA-Z0-9-]+\.)+[a-zA-Z]{2,}$""".r

  private val jwtLifetimeMs = 60L * 60L * 1000L

  private val cachedJwt = TimedCache[String]()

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
    with_credentials(event, ctx.config.blueskyIdentifier, ctx.config.blueskyPassword, "Bluesky") { (id, pw) =>
      event.getSubcommandName match
        case "profile" =>
          defer(event, ctx, "Error fetching data :x:")(withSession(event, id, pw)(handleProfile(event, _)))
        case "search" =>
          defer(event, ctx, "Error loading posts :x:")(withSession(event, id, pw)(handleSearch(event, _)))
        case _ => ()
    }

  private def withSession(event: SlashCommandInteractionEvent, identifier: String, password: String)(
      body: String => Unit
  ): Unit =
    ensureSession(identifier, password) match
      case None      => fail(event, "Failed to log in to Bluesky :no_entry:")
      case Some(jwt) => body(jwt)

  private def ensureSession(identifier: String, password: String): Option[String] =
    cachedJwt.get_or_load {
      val body = DataObject.empty.put("identifier", identifier).put("password", password).toString
      val resp = HttpJson.postJsonWithResponse(
        "https://bsky.social/xrpc/com.atproto.server.createSession",
        body
      )
      if resp.statusCode() >= 300 then None
      else Json.opt_string(DataObject.fromJson(resp.body()), "accessJwt").map((_, jwtLifetimeMs))
    }

  private def authHeader(jwt: String): Map[String, String] =
    Map("Authorization" -> s"Bearer $jwt")

  private def handleProfile(event: SlashCommandInteractionEvent, jwt: String): Unit =
    var handle = event.getOption("handle").getAsString.replaceAll("^@", "")
    if !handlePattern.matches(handle) then
      fail(event, "That handle is invalid :x:")
      return
    val resolveResp = HttpJson.get(
      s"https://bsky.social/xrpc/com.atproto.identity.resolveHandle?handle=${UrlCodec.encode(handle)}",
      headers = authHeader(jwt)
    )
    if resolveResp.statusCode() >= 300 then throw new RuntimeException("resolve")
    val did = DataObject.fromJson(resolveResp.body()).getString("did")
    val profileResp = HttpJson.get(
      s"https://bsky.social/xrpc/app.bsky.actor.getProfile?actor=${UrlCodec.encode(did)}",
      headers = authHeader(jwt)
    )
    if profileResp.statusCode() >= 300 then throw new RuntimeException("profile")
    val profile = DataObject.fromJson(profileResp.body())
    val display = Json.opt_string(profile, "displayName").getOrElse(handle)
    val embed = EmbedBuilder()
      .setColor(ExerinityCorpus.Accent)
      .setTitle(display)
      .setUrl(s"https://bsky.app/profile/$handle")
      .setDescription(Json.opt_string(profile, "description").getOrElse("No description"))
    Json.opt_string(profile, "avatar").foreach(embed.setThumbnail)
    Json.opt_string(profile, "banner").foreach(embed.setImage)
    embed.addField("Followers", profile.getInt("followersCount", 0).toString, true)
    embed.addField("Following", profile.getInt("followsCount", 0).toString, true)
    embed.addField("Posts", profile.getInt("postsCount", 0).toString, true)
    val feedResp = HttpJson.get(
      s"https://bsky.social/xrpc/app.bsky.feed.getAuthorFeed?actor=${UrlCodec.encode(did)}&limit=5",
      headers = authHeader(jwt)
    )
    if feedResp.statusCode() == 200 then
      val posts = Json
        .objects(DataObject.fromJson(feedResp.body()).getArray("feed"))
        .map(item => formatPostLine(item.getObject("post"), handle))
      if posts.nonEmpty then embed.addField("Recent posts", posts.mkString("\n"), false)
    event.getHook.editOriginalEmbeds(embed.build()).queue()

  private def handleSearch(event: SlashCommandInteractionEvent, jwt: String): Unit =
    val query = event.getOption("query").getAsString
    val resp = HttpJson.get(
      s"https://bsky.social/xrpc/app.bsky.feed.searchPosts?q=${UrlCodec.encode(query)}&limit=5",
      headers = authHeader(jwt)
    )
    if resp.statusCode() >= 300 then throw new RuntimeException("search")
    val posts = Json.objects(DataObject.fromJson(resp.body()).getArray("posts"))
    val desc =
      if posts.isEmpty then "No posts"
      else
        posts.map { p =>
          val author = p.getObject("author")
          val authorHandle = author.getString("handle", "?")
          val authorName = Json.opt_string(author, "displayName").getOrElse(authorHandle)
          val line = formatPostLine(p, authorHandle)
          s"$line - by [$authorName](https://bsky.app/profile/$authorHandle)"
        }.mkString("\n")
    val embed = EmbedBuilder().setColor(ExerinityCorpus.Accent).setTitle(s""""$query"""").setDescription(desc).build()
    event.getHook.editOriginalEmbeds(embed).queue()

  private def formatPostLine(post: DataObject, profileHandle: String): String =
    val uri = post.getString("uri", "")
    val postId = uri.split("/").lastOption.getOrElse("?")
    val record = post.getObject("record")
    val text = clip(Json.opt_string(record, "text").map(_.trim).filter(_.nonEmpty).getOrElse("(No Text)"), 150)
    val created = Json.opt_string(record, "createdAt").flatMap(parseIsoInstant).getOrElse(0L)
    val ts = if created > 0 then s" <t:$created:R>" else ""
    s"[$text](https://bsky.app/profile/$profileHandle/post/$postId)$ts"

  private def parseIsoInstant(iso: String): Option[Long] =
    try Some(java.time.Instant.parse(iso).getEpochSecond)
    catch case _: Throwable => None