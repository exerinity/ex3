package com.exerinity.ex3.commands.media

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.corpus.GuardCorpus.{require_guild, with_key}
import com.exerinity.ex3.corpus.ReplyCorpus.{defer, no_results}
import com.exerinity.ex3.services.{ComponentSessions, HttpJson, UrlCodec}
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.events.interaction.component.ButtonInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}
import net.dv8tion.jda.api.interactions.components.buttons.Button
import net.dv8tion.jda.api.interactions.components.ActionRow

object UnsplashCommand extends SlashCommand:

  def name: String = "unsplash"

  def data =
    Commands
      .slash(name, "🟪 MEDIA: searches unsplash")
      .addOptions(OptionData(OptionType.STRING, "query", "the query to search for", true))

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    if !require_guild(event) then return
    with_key(event, ctx.config.unsplashClientId, "Unsplash client ID") { clientId =>
      defer(event, ctx, "An error occurred while fetching :no_entry:")(search(event, clientId))
    }

  private def search(event: SlashCommandInteractionEvent, clientId: String): Unit =
    val enc = UrlCodec.encode(event.getOption("query").getAsString)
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
    if results == null || results.isEmpty then no_results(event)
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
      event.getHook.editOriginalEmbeds(buildEmbed(images, 0)).setComponents(row).queue { message =>
        ComponentSessions.unsplash.put(
          message.getIdLong,
          ComponentSessions.UnsplashSession(event.getUser.getIdLong, images, 0)
        )
      }

  def onPageButton(event: ButtonInteractionEvent): Unit =
    val session = ComponentSessions.unsplash.claim(event)
    if session == null then return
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
      .setColor(ExerinityCorpus.Accent)
      .setTitle(image.title)
      .setImage(image.imageUrl)
      .setAuthor(image.authorName, image.authorUrl, image.authorIcon)
      .build()
