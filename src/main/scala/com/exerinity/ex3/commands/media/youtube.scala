package com.exerinity.ex3.commands.media

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.corpus.GuardCorpus.with_key
import com.exerinity.ex3.corpus.ReplyCorpus.{NoResults, defer, defer_edit, no_results}
import com.exerinity.ex3.corpus.TextCorpus.clip
import com.exerinity.ex3.services.{ComponentSessions, HttpJson, Json, UrlCodec}
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.events.interaction.component.StringSelectInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}
import net.dv8tion.jda.api.interactions.components.selections.StringSelectMenu
import net.dv8tion.jda.api.interactions.components.buttons.Button
import net.dv8tion.jda.api.interactions.components.ActionRow
import net.dv8tion.jda.api.utils.data.DataObject

import java.time.format.DateTimeFormatter
import java.time.ZoneId

object YoutubeCommand extends SlashCommand:

  private val QuotaFailure =
    "An error occurred, the API quota limit has probably been hit\n\nI wanted to use Invidious for this command but they keep going down so I am forced to use YouTube's limited official API :("

  def name: String = "youtube"

  def data =
    Commands
      .slash(name, "🟪 MEDIA: search YouTube videos")
      .addOptions(OptionData(OptionType.STRING, "query", "the search term", true))

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    with_key(event, ctx.config.youtubeApiKey, "YouTube API key") { apiKey =>
      defer(event, ctx, QuotaFailure)(search(event, apiKey))
    }

  private def search(event: SlashCommandInteractionEvent, apiKey: String): Unit =
    val enc = UrlCodec.encode(event.getOption("query").getAsString)
    val searchUrl =
      s"https://www.googleapis.com/youtube/v3/search?part=snippet&type=video&maxResults=15&q=$enc&key=$apiKey"
    val data = DataObject.fromJson(HttpJson.get(searchUrl).body())
    val items = data.getArray("items")
    if items == null || items.isEmpty then no_results(event)
    else
      val menu = StringSelectMenu
        .create("select_video")
        .setPlaceholder("Choose a video")
        .setMaxValues(1)
      (0 until items.length()).foreach { i =>
        val v = items.getObject(i)
        val id = v.getObject("id").getString("videoId")
        val sn = v.getObject("snippet")
        menu.addOption(
          sn.getString("title", "").take(100),
          id,
          sn.getString("channelTitle", "").take(50)
        )
      }
      val row = ActionRow.of(menu.build())
      val ids = (0 until items.length()).map { i =>
        items.getObject(i).getObject("id").getString("videoId")
      }
      event.getHook
        .editOriginalEmbeds(
          EmbedBuilder().setColor(ExerinityCorpus.Accent).setDescription("Select a video...").build()
        )
        .setComponents(row)
        .queue { msg =>
          ComponentSessions.youtube.put(
            msg.getIdLong,
            ComponentSessions.YoutubeSession(event.getUser.getIdLong, apiKey, ids.toSeq)
          )
        }

  def onVideoSelect(event: StringSelectInteractionEvent, ctx: Corpus): Unit =
    val session = ComponentSessions.youtube.claim(event)
    if session == null then return
    val videoId = event.getValues.get(0)
    defer_edit(event, ctx, NoResults)(showVideo(event, videoId, session.apiKey))

  private def showVideo(event: StringSelectInteractionEvent, videoId: String, apiKey: String): Unit =
    val videoUrl =
      s"https://www.googleapis.com/youtube/v3/videos?part=snippet,statistics&id=$videoId&key=$apiKey"
    val videoData = DataObject.fromJson(HttpJson.get(videoUrl).body())
    val items = videoData.getArray("items")
    if items == null || items.isEmpty then no_results(event)
    else
      val video = items.getObject(0)
      val snippet = video.getObject("snippet")
      val stats = video.getObject("statistics")
      val dislikes =
        try
          val d = DataObject.fromJson(
            HttpJson.get(s"https://returnyoutubedislikeapi.com/votes?videoId=$videoId").body()
          )
          d.getInt("dislikes", 0)
        catch case _: Throwable => 0
      val desc = clip(snippet.getString("description", ""), 500)
      val embed = EmbedBuilder()
        .setTitle(snippet.getString("title", ""))
        .setUrl(s"https://www.youtube.com/watch?v=$videoId")
        .setDescription(if desc.nonEmpty then desc else "No description available.")
        .setColor(ExerinityCorpus.Accent)
        .setAuthor(snippet.getString("channelTitle", ""), null, null)
      embed.addField(
        "Views",
        formatInt(stats.getString("viewCount", "")),
        true
      )
      embed.addField("Likes", formatInt(stats.getString("likeCount", "")), true)
      embed.addField(
        "Dislikes (est)",
        if dislikes > 0 then dislikes.toString else "N/A",
        true
      )
      val published = snippet.getString("publishedAt", "")
      if published.nonEmpty then
        val fmt = DateTimeFormatter.ofPattern("dd MMM yyyy")
        val dt =
          java.time.Instant.parse(published).atZone(ZoneId.of("Europe/London")).format(fmt)
        embed.addField("Published", dt, true)
      Json.opt_object(snippet, "thumbnails")
        .flatMap(Json.opt_object(_, "maxres"))
        .flatMap(Json.opt_string(_, "url"))
        .foreach(embed.setThumbnail(_))
      val buttons = ActionRow.of(
        Button.link(s"https://www.youtube.com/watch?v=$videoId", "Watch"),
        Button.link(s"https://i.ytimg.com/vi/$videoId/maxresdefault.jpg", "Thumbnail"),
        Button.link(
          s"https://www.youtube.com/channel/${snippet.getString("channelId", "")}",
          snippet.getString("channelTitle", "")
        )
      )
      ComponentSessions.youtube.remove(event.getMessageIdLong)
      event.getHook.editOriginalEmbeds(embed.build()).setComponents(buttons).queue()

  private def formatInt(raw: String): String =
    raw.toLongOption.map(n => f"$n%,d").getOrElse("N/A")
