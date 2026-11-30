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
import net.dv8tion.jda.api.interactions.components.ActionRow
import net.dv8tion.jda.api.utils.data.DataObject

import java.awt.Color
import java.net.URLEncoder
import java.nio.charset.StandardCharsets

object ThumbnailCommand extends SlashCommand:

  def name: String = "thumbnail"

  def data =
    Commands
      .slash(name, "🟪 MEDIA: search YouTube for videos then show its thumbnail")
      .addOptions(OptionData(OptionType.STRING, "query", "the search term to find videos", true))

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    ctx.config.youtubeApiKey match
      case None =>
        event.replyEmbeds(red("YouTube API key is not configured :x:")).queue()
      case Some(apiKey) =>
        val query = event.getOption("query").getAsString
        val enc = URLEncoder.encode(query, StandardCharsets.UTF_8)
        try
          val data =
            DataObject.fromJson(
              HttpJson
                .get(
                  s"https://www.googleapis.com/youtube/v3/search?part=snippet&type=video&maxResults=15&q=$enc&key=$apiKey"
                )
                .body()
            )
          val items = data.getArray("items")
          if items == null || items.isEmpty then event.replyEmbeds(red("No results :no_entry:")).queue()
          else
            val menu =
              StringSelectMenu
                .create("select_thumbnail")
                .setPlaceholder("Choose a video")
                .setMaxValues(1)
            val entries = (0 until items.length()).map { i =>
              val v = items.getObject(i)
              val id = v.getObject("id").getString("videoId")
              val sn = v.getObject("snippet")
              menu.addOption(sn.getString("title", "").take(100), id, sn.getString("channelTitle", "").take(50))
              ComponentSessions.ThumbnailItem(
                id,
                sn.getString("title", ""),
                sn.getString("channelTitle", "")
              )
            }
            val row = ActionRow.of(menu.build())
            event
              .replyEmbeds(
                EmbedBuilder().setColor(ExerinityCorpus.Accent).setDescription("Select a video...").build()
              )
              .setComponents(row)
              .queue { hook =>
                hook.retrieveOriginal().queue { message =>
                  ComponentSessions.putThumbnail(
                    message.getIdLong,
                    ComponentSessions.ThumbnailSession(event.getUser.getIdLong, entries),
                    60000L
                  )
                }
              }
        catch
          case _: Throwable => event.replyEmbeds(red("No results :no_entry:")).queue()

  def onVideoSelect(event: StringSelectInteractionEvent): Unit =
    val session = ComponentSessions.getThumbnail(event.getMessageIdLong)
    if session == null || event.getUser.getIdLong != session.userId then return
    val videoId = event.getValues.get(0)
    val selected = session.items.find(_.videoId == videoId).getOrElse(session.items.head)
    val footer =
      s"If you see nothing, the thumbnail might still be processing, this uses 'maxresdefault.jpg', others might have loaded\n720: https://i.ytimg.com/vi/$videoId/hqdefault.jpg\n480: https://i.ytimg.com/vi/$videoId/mqdefault.jpg\n360: https://i.ytimg.com/vi/$videoId/sddefault.jpg\n120: https://i.ytimg.com/vi/$videoId/default.jpg"
    val embed = EmbedBuilder()
      .setColor(ExerinityCorpus.Accent)
      .setFooter(footer)
      .setTitle(selected.title)
      .setUrl(s"https://www.youtube.com/watch?v=$videoId")
      .setImage(s"https://i.ytimg.com/vi/$videoId/maxresdefault.jpg")
      .setAuthor(selected.channelTitle, null, null)
      .build()
    ComponentSessions.removeThumbnail(event.getMessageIdLong)
    event.deferEdit().queue(
      _ => event.getHook.editOriginalEmbeds(embed).setComponents().queue(),
      _.printStackTrace()
    )

  private def red(text: String) = EmbedBuilder().setColor(Color.RED).setDescription(text).build()
