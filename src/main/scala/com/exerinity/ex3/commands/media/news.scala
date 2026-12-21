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

object NewsCommand extends SlashCommand:

  private val placeholderThumb =
    "https://play-lh.googleusercontent.com/6KQ00L4x1chqICKemSjJgOJVQZlcbtHX8v81IIneLsU3RWR4nZ-87BiqzHCKhpKurbLf=w240-h480-rw"

  def name: String = "news"

  def data =
    Commands
      .slash(name, "🟪 MEDIA: search news")
      .addOptions(OptionData(OptionType.STRING, "query", "query to search", true))

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    if !event.isFromGuild then
      event
        .replyEmbeds(red("This command can only be used in a server I'm in :no_entry:"))
        .queue()
      return
    ctx.config.newsApiKey match
      case None =>
        event.replyEmbeds(red("News API key is not configured :x:")).queue()
      case Some(apiKey) =>
        val query = event.getOption("query").getAsString
        val enc = URLEncoder.encode(query, StandardCharsets.UTF_8)
        event.deferReply().queue(
          _ =>
            try search(event, enc, apiKey)
            catch case _: Throwable => event.getHook.editOriginalEmbeds(red("Failed to search news :no_entry:")).queue()
          ,
          _.printStackTrace()
        )

  private def search(event: SlashCommandInteractionEvent, enc: String, apiKey: String): Unit =
    val arr = net.dv8tion.jda.api.utils.data.DataObject
      .fromJson(HttpJson.get(s"https://newsapi.org/v2/everything?q=$enc&apiKey=$apiKey").body())
      .getArray("articles")
    if arr == null || arr.isEmpty then event.getHook.editOriginalEmbeds(red("No results :no_entry:")).queue()
    else
      val articles = (0 until arr.length()).map { i =>
        val a = arr.getObject(i)
        val src = a.getObject("source")
        ComponentSessions.NewsArticle(
          src.getString("name", ""),
          a.getString("title", ""),
          Option(a.getString("content", null)).getOrElse("No content ??"),
          Option(a.getString("url", null)).getOrElse("https://google.com"),
          Option(a.getString("urlToImage", null))
        )
      }.toSeq
      val embed = buildEmbed(articles, 0)
      val row = ActionRow.of(
        Button.primary("previous", "Previous"),
        Button.primary("next", "Next")
      )
      event.getHook.editOriginalEmbeds(embed).setComponents(row).queue { message =>
        ComponentSessions.putNews(
          message.getIdLong,
          ComponentSessions.NewsSession(event.getUser.getIdLong, articles, 0),
          60000L
        )
      }

  def onPageButton(event: ButtonInteractionEvent): Unit =
    val session = ComponentSessions.getNews(event.getMessageIdLong)
    if session == null then return
    if event.getUser.getIdLong != session.userId then
      event.replyEmbeds(red("This is not for you")).setEphemeral(true).queue()
      return
    if event.getComponentId == "previous" then
      session.current -= 1
      if session.current < 0 then session.current = session.articles.length - 1
    else
      session.current += 1
      if session.current >= session.articles.length then session.current = 0
    event.editMessageEmbeds(buildEmbed(session.articles, session.current)).queue()

  private def buildEmbed(articles: Seq[ComponentSessions.NewsArticle], index: Int): net.dv8tion.jda.api.entities.MessageEmbed =
    val a = articles(index)
    val builder = EmbedBuilder()
      .setAuthor(a.sourceName, null, null)
      .setTitle(a.title)
      .setColor(ExerinityCorpus.Accent)
      .setDescription(a.content)
      .setUrl(a.url)
      .setThumbnail(a.imageUrl.getOrElse(placeholderThumb))
      .setFooter(s"Page ${index + 1} of ${articles.length}")
    builder.build()

  private def red(text: String) = EmbedBuilder().setColor(Color.RED).setDescription(text).build()
