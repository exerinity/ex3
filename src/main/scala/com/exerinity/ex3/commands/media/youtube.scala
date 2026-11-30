package com.exerinity.ex3.commands.media

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.services.{ComponentSessions, HttpJson}
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.events.interaction.component.StringSelectInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}
import net.dv8tion.jda.api.interactions.components.selections.StringSelectMenu
import net.dv8tion.jda.api.interactions.components.buttons.Button
import net.dv8tion.jda.api.interactions.components.ActionRow
import net.dv8tion.jda.api.utils.data.{DataArray, DataObject}

import java.awt.Color
import java.net.URLEncoder
import java.nio.charset.StandardCharsets
import java.time.format.DateTimeFormatter
import java.time.ZoneId

object YoutubeCommand extends SlashCommand:

  def name: String = "youtube"

  def data =
    Commands
      .slash(name, "🟪 MEDIA: search YouTube videos")
      .addOptions(OptionData(OptionType.STRING, "query", "the search term", true))

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    ctx.config.youtubeApiKey match
      case None =>
        event.replyEmbeds(red("YouTube API key is not configured :x:")).queue()
      case Some(apiKey) =>
        event.deferReply().queue(
          _ =>
            val query = event.getOption("query").getAsString
            val enc = URLEncoder.encode(query, StandardCharsets.UTF_8)
            val searchUrl =
              s"https://www.googleapis.com/youtube/v3/search?part=snippet&type=video&maxResults=15&q=$enc&key=$apiKey"
            try
              val resp = HttpJson.get(searchUrl)
              val data = DataObject.fromJson(resp.body())
              val items = data.getArray("items")
              if items == null || items.isEmpty then
                event.getHook
                  .editOriginalEmbeds(red("No results :no_entry:"))
                  .setComponents()
                  .queue()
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
                    ComponentSessions.putYoutube(
                      msg.getIdLong,
                      ComponentSessions.YoutubeSession(event.getUser.getIdLong, apiKey, ids.toSeq),
                      60000L
                    )
                  }
            catch
              case _: Throwable =>
                event.getHook
                  .editOriginal(
                    "An error occurred, the API quota limit has probably been hit\n\nI wanted to use Invidious for this command but they keep going down so I am forced to use YouTube's limited official API :("
                  )
                  .queue()
          ,
          _.printStackTrace()
        )

  def onVideoSelect(event: StringSelectInteractionEvent, ctx: Corpus): Unit =
    val session = ComponentSessions.getYoutube(event.getMessageIdLong)
    if session == null || event.getUser.getIdLong != session.userId then return
    val videoId = event.getValues.get(0)
    val apiKey = session.apiKey
    event.deferEdit().queue(
      _ =>
        try
          val videoUrl =
            s"https://www.googleapis.com/youtube/v3/videos?part=snippet,statistics&id=$videoId&key=$apiKey"
          val videoData = DataObject.fromJson(HttpJson.get(videoUrl).body())
          val items = videoData.getArray("items")
          if items == null || items.isEmpty then
            event.getHook.editOriginalEmbeds(red("No results :no_entry:")).setComponents().queue()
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
            val desc = snippet.getString("description", "")
            val shortDesc =
              if desc.length > 500 then desc.take(500) + "..." else desc
            val embed = EmbedBuilder()
              .setTitle(snippet.getString("title", ""))
              .setUrl(s"https://www.youtube.com/watch?v=$videoId")
              .setDescription(if shortDesc.nonEmpty then shortDesc else "No description available.")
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
            val thumbs = snippet.getObject("thumbnails")
            if thumbs != null && !thumbs.isNull("maxres") then
              embed.setThumbnail(thumbs.getObject("maxres").getString("url"))
            val buttons = ActionRow.of(
              Button.link(s"https://www.youtube.com/watch?v=$videoId", "Watch"),
              Button.link(s"https://i.ytimg.com/vi/$videoId/maxresdefault.jpg", "Thumbnail"),
              Button.link(
                s"https://www.youtube.com/channel/${snippet.getString("channelId", "")}",
                snippet.getString("channelTitle", "")
              )
            )
            ComponentSessions.removeYoutube(event.getMessageIdLong)
            event.getHook.editOriginalEmbeds(embed.build()).setComponents(buttons).queue()
        catch
          case _: Throwable =>
            event.getHook.editOriginalEmbeds(red("No results :no_entry:")).setComponents().queue()
      ,
      _.printStackTrace()
    )

  private def formatInt(raw: String): String =
    raw.toLongOption.map(n => f"$n%,d").getOrElse("N/A")

  private def red(text: String) = EmbedBuilder().setColor(Color.RED).setDescription(text).build()
