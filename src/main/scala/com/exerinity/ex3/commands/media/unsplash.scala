package com.exerinity.ex3.commands.media

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.services.{ComponentSessions, HttpJson}
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.events.interaction.component.ButtonInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}
import net.dv8tion.jda.api.interactions.components.buttons.Button
import net.dv8tion.jda.api.interactions.components.ActionRow
import java.awt.Color
import java.net.URLEncoder
import java.nio.charset.StandardCharsets

object UnsplashCommand extends SlashCommand:

  def name: String = "unsplash"

  def data =
    Commands
      .slash(name, "🟪 MEDIA: searches unsplash")
      .addOptions(OptionData(OptionType.STRING, "query", "the query to search for", true))

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    if !event.isFromGuild then
      event
        .reply(":x: This command doesn't yet work outside of servers I'm in")
        .setEphemeral(true)
        .queue()
      return
    ctx.config.unsplashClientId match
      case None =>
        event
          .replyEmbeds(
            EmbedBuilder()
              .setColor(Color.RED)
              .setDescription("Unsplash client ID is not configured :x:")
              .build()
          )
          .queue()
      case Some(clientId) =>
        try
          val query = event.getOption("query").getAsString
          val enc = URLEncoder.encode(query, StandardCharsets.UTF_8)
          val results =
            net.dv8tion.jda.api.utils.data.DataObject
              .fromJson(
                HttpJson
                  .get(
                    s"https://api.unsplash.com/search/photos?query=$enc&per_page=5&client_id=$clientId"
                  )
                  .body()
              )
              .getArray("results")
          if results == null || results.isEmpty then
            event.reply("No content found").setEphemeral(true).queue()
          else
            val images = (0 until results.length()).map { i =>
              val img = results.getObject(i)
              val user = img.getObject("user")
              ComponentSessions.UnsplashImage(
                img.getString("alt_description", "Untitled"),
                img.getObject("urls").getString("regular", ""),
                user.getString("name", ""),
                user.getObject("profile_image").getString("small", ""),
                user.getObject("links").getString("html", "")
              )
            }
            val row = ActionRow.of(
              Button.primary("unsplash_previous", "Previous"),
              Button.primary("unsplash_next", "Next")
            )
            event.replyEmbeds(buildEmbed(images, 0)).setComponents(row).queue { hook =>
              hook.retrieveOriginal().queue { message =>
                ComponentSessions.putUnsplash(
                  message.getIdLong,
                  ComponentSessions.UnsplashSession(event.getUser.getIdLong, images, 0),
                  60000L
                )
              }
            }
        catch
          case _: Throwable => event.reply("An error occurred while fetching the items").queue()

  def onPageButton(event: ButtonInteractionEvent): Unit =
    val session = ComponentSessions.getUnsplash(event.getMessageIdLong)
    if session == null then return
    if event.getUser.getIdLong != session.userId then
      event.reply("This is not for you").setEphemeral(true).queue()
      return
    if event.getComponentId == "unsplash_previous" then
      session.current -= 1
      if session.current < 0 then session.current = session.images.length - 1
    else
      session.current += 1
      if session.current >= session.images.length then session.current = 0
    event.editMessageEmbeds(buildEmbed(session.images, session.current)).queue()

  private def buildEmbed(images: Seq[ComponentSessions.UnsplashImage], index: Int) =
    val image = images(index)
    EmbedBuilder()
      .setColor(new Color(0x4a, 0x29, 0xc2))
      .setTitle(image.title)
      .setImage(image.imageUrl)
      .setAuthor(image.authorName, image.authorUrl, image.authorIcon)
      .build()
