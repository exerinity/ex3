package com.exerinity.ex3.commands.media

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.corpus.OptionCorpus.opt_text
import com.exerinity.ex3.corpus.ReplyCorpus.{defer, fail, no_results}
import com.exerinity.ex3.services.{HttpJson, Json, UrlCodec}
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData, SubcommandData}
import net.dv8tion.jda.api.utils.data.{DataArray, DataObject}

import java.awt.Color
import java.time.Instant
import java.time.ZoneId
import java.time.format.DateTimeFormatter

object HackernewsCommand extends SlashCommand:

  def name: String = "hackernews"

  private val newsTypes = Seq("top", "new", "best", "ask", "show", "job")

  def data =
    Commands
      .slash(name, "🟪 MEDIA: hacker news API stuff")
      .addSubcommands(
        new SubcommandData("news", "🟪 MEDIA: get top hacker news stories").addOptions(
          OptionData(OptionType.STRING, "type", "type of stories to fetch", false).addChoices(
            newsTypes.map(t => new net.dv8tion.jda.api.interactions.commands.Command.Choice(
              t.capitalize,
              t
            ))*
          )
        ),
        new SubcommandData("user", "🟪 MEDIA: get Hacker News user profile").addOptions(
          OptionData(OptionType.STRING, "username", "username", true)
        ),
        new SubcommandData("item", "🟪 MEDIA: get specific Hacker News item by ID").addOptions(
          OptionData(OptionType.INTEGER, "id", "item ID", true)
        ),
        new SubcommandData("search", "🟪 MEDIA: search Hacker News stories").addOptions(
          OptionData(OptionType.STRING, "query", "search term", true)
        ),
        new SubcommandData("latest", "🟪 MEDIA: get the latest Hacker News entry")
      )

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    defer(event, ctx, "Failed to reach hn :no_entry:") {
      event.getSubcommandName match
        case "news" =>
          if !event.isFromGuild then fail(event, "This subcommand is only available in a server :no_entry:")
          else handleNews(event)
        case "user"   => handleUser(event)
        case "item"   => handleItem(event)
        case "search" => handleSearch(event)
        case "latest" => handleLatest(event)
        case _        => ()
    }

  private val endpointMap = Map(
    "top" -> "topstories",
    "new" -> "newstories",
    "best" -> "beststories",
    "ask" -> "askstories",
    "show" -> "showstories",
    "job" -> "jobstories"
  )

  private def handleNews(event: SlashCommandInteractionEvent): Unit =
    val typ = opt_text(event, "type").getOrElse("top")
    val endpoint = endpointMap.getOrElse(typ, "topstories")
    val resp = HttpJson.get(s"https://hacker-news.firebaseio.com/v0/$endpoint.json")
    if resp.statusCode() >= 300 then no_results(event)
    else
      val ids = DataArray.fromJson(resp.body())
      val storyIds = (0 until math.min(5, ids.length())).map(ids.getInt(_))
      val stories = storyIds.flatMap(fetchItem)
      val title = typ.capitalize + " Hacker News"
      val embed = EmbedBuilder().setColor(ExerinityCorpus.Accent).setTitle(title)
      stories.foreach(s => embed.addField(s.title, storyField(s), false))
      event.getHook.editOriginalEmbeds(embed.build()).queue()

  private def fetchItem(id: Int): Option[Story] =
    try
      val resp = HttpJson.get(s"https://hacker-news.firebaseio.com/v0/item/$id.json")
      if resp.statusCode() >= 300 then None
      else
        val o = DataObject.fromJson(resp.body())
        Some(
          Story(
            o.getInt("id", id),
            Json.opt_string(o, "title").getOrElse("Untitled"),
            o.getInt("score", 0),
            o.getInt("descendants", 0),
            Json.opt_string(o, "by").getOrElse("Unknown"),
            Json.opt_string(o, "url")
          )
        )
    catch case _: Throwable => None

  private final case class Story(
      id: Int,
      title: String,
      score: Int,
      descendants: Int,
      by: String,
      url: Option[String]
  )

  private def storyField(s: Story): String =
    val src = s.url.map(u => s"\n[Source]($u)").getOrElse("")
    s"[Link](https://news.ycombinator.com/item?id=${s.id}) | Score: ${s.score} | Comments: ${s.descendants}\nBy: ${s.by}$src"

  private def handleUser(event: SlashCommandInteractionEvent): Unit =
    val username = UrlCodec.encode(event.getOption("username").getAsString.trim)
    val resp = HttpJson.get(s"https://hacker-news.firebaseio.com/v0/user/$username.json")
    if resp.statusCode() >= 300 then no_results(event)
    else
      val user = DataObject.fromJson(resp.body())
      if user.isNull("id") then no_results(event)
      else
        val created = user.getLong("created", 0L)
        val date =
          if created > 0 then
            DateTimeFormatter.ISO_LOCAL_DATE.format(
              Instant.ofEpochSecond(created).atZone(ZoneId.systemDefault())
            )
          else "Unknown"
        val subCount = Json.opt_array(user, "submitted").map(_.length()).getOrElse(0)
        val embed = EmbedBuilder()
          .setColor(ExerinityCorpus.Accent)
          .setTitle(user.getString("id"))
          .addField("Karma", user.getInt("karma", 0).toString, true)
          .addField("Created", date, true)
          .addField("Submissions", subCount.toString, true)
          .addField("About", Json.opt_string(user, "about").getOrElse("No description provided"), false)
          .build()
        event.getHook.editOriginalEmbeds(embed).queue()

  private def handleItem(event: SlashCommandInteractionEvent): Unit =
    val id = event.getOption("id").getAsInt
    val resp = HttpJson.get(s"https://hacker-news.firebaseio.com/v0/item/$id.json")
    if resp.statusCode() >= 300 then no_results(event)
    else
      val item = DataObject.fromJson(resp.body())
      if item.isNull("id") then no_results(event)
      else
        val title =
          Json.opt_string(item, "title")
            .orElse(Json.opt_string(item, "text").map(_.take(50)))
            .getOrElse("Item")
        val embed = EmbedBuilder()
          .setColor(ExerinityCorpus.Accent)
          .setTitle(title)
          .setDescription(s"[Link](https://news.ycombinator.com/item?id=$id)")
          .addField("Type", Json.opt_string(item, "type").getOrElse("Unknown"), true)
          .addField("By", Json.opt_string(item, "by").getOrElse("Unknown"), true)
          .addField(
            "Time",
            formatEpoch(item.getLong("time", 0L)),
            true
          )
          .addField("Score", item.getInt("score", -1).toString, true)
          .addField("Comments", item.getInt("descendants", 0).toString, true)
          .setFooter("Hacker News - news.ycombinator.com")
        Json.opt_string(item, "url").foreach(u => embed.addField("URL", u, false))
        Json.opt_string(item, "text").foreach(t => embed.addField("Content", t.take(500), false))
        event.getHook.editOriginalEmbeds(embed.build()).queue()

  private def handleSearch(event: SlashCommandInteractionEvent): Unit =
    val query = event.getOption("query").getAsString
    val enc = UrlCodec.encode(query)
    val resp = HttpJson.get(s"http://hn.algolia.com/api/v1/search?query=$enc&tags=story")
    if resp.statusCode() >= 300 then no_results(event)
    else
      val data = DataObject.fromJson(resp.body())
      val hits = data.getArray("hits")
      if hits == null || hits.isEmpty then no_results(event)
      else
        val embed = EmbedBuilder().setColor(Color(0xFF, 0x66, 0x00)).setTitle(query)
        (0 until math.min(5, hits.length())).foreach { i =>
          val hit = hits.getObject(i)
          val oid = hit.getString("objectID", "?")
          val title = Json.opt_string(hit, "title").getOrElse("Untitled")
          val pts = hit.getInt("points", 0)
          val comments = hit.getInt("num_comments", 0)
          val author = Json.opt_string(hit, "author").getOrElse("Unknown")
          embed.addField(
            title,
            s"[Link](https://news.ycombinator.com/item?id=$oid) | Points: $pts | Comments: $comments\nBy: $author",
            false
          )
        }
        event.getHook.editOriginalEmbeds(embed.build()).queue()

  private def handleLatest(event: SlashCommandInteractionEvent): Unit =
    val maxResp = HttpJson.get("https://hacker-news.firebaseio.com/v0/maxitem.json")
    if maxResp.statusCode() >= 300 then no_results(event)
    else
      val maxId = maxResp.body().trim.toIntOption.getOrElse(0)
      val itemResp = HttpJson.get(s"https://hacker-news.firebaseio.com/v0/item/$maxId.json")
      if itemResp.statusCode() >= 300 then no_results(event)
      else
        val item = DataObject.fromJson(itemResp.body())
        val embed = EmbedBuilder()
          .setColor(Color(0xFF, 0x66, 0x00))
          .setDescription(s"[Link](https://news.ycombinator.com/item?id=$maxId)")
          .addField("ID", maxId.toString, true)
          .addField("Type", Json.opt_string(item, "type").getOrElse("Unknown"), true)
          .addField("By", Json.opt_string(item, "by").getOrElse("Unknown"), true)
          .addField("Time", formatEpoch(item.getLong("time", 0L)), true)
          .setFooter("Hacker News - news.ycombinator.com")
        Json.opt_string(item, "title").foreach(embed.setTitle(_))
        Json.opt_string(item, "text").foreach(t => embed.addField("Content", t.take(500), false))
        Json.opt_string(item, "url").foreach(u => embed.addField("URL", u, false))
        event.getHook.editOriginalEmbeds(embed.build()).queue()

  private def formatEpoch(sec: Long): String =
    if sec <= 0 then "Unknown"
    else
      DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm:ss").format(
        Instant.ofEpochSecond(sec).atZone(ZoneId.systemDefault())
      )