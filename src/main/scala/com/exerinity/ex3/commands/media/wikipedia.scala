package com.exerinity.ex3.commands.media

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.services.HttpJson
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}
import net.dv8tion.jda.api.interactions.components.ActionRow
import net.dv8tion.jda.api.interactions.components.buttons.Button
import net.dv8tion.jda.api.utils.data.DataObject

import java.awt.Color
import java.net.URLEncoder
import java.nio.charset.StandardCharsets

object WikipediaCommand extends SlashCommand:

  def name: String = "wikipedia"

  def data =
    Commands
      .slash(name, "🟪 MEDIA: get a snippet of a wikipedia article")
      .addOptions(OptionData(OptionType.STRING, "query", "query to search", true))

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    val query = event.getOption("query").getAsString
    val enc = URLEncoder.encode(query, StandardCharsets.UTF_8).replace("+", "%20")
    event.deferReply().queue(
      _ =>
        try search(event, query, enc)
        catch case _: Throwable => event.getHook.editOriginal("No articles found").queue()
      ,
      _.printStackTrace()
    )

  private def search(event: SlashCommandInteractionEvent, query: String, enc: String): Unit =
    val data =
      DataObject.fromJson(HttpJson.get(s"https://en.wikipedia.org/api/rest_v1/page/summary/$enc").body())
    val pageType = data.getString("type", "")
    if pageType == "https://mediawiki.org/wiki/HyperSwitch/errors/not_found" then
      event.getHook.editOriginalEmbeds(red("No results :no_entry:")).queue()
    else
      val urls = data.getObject("content_urls").getObject("desktop")
      val row = ActionRow.of(
        Button.link(urls.getString("page"), "Read"),
        Button.link(urls.getString("talk"), "Talk"),
        Button.link(urls.getString("edit"), "Edit"),
        Button.link(urls.getString("revisions"), "Edit History")
      )
      val description = data.getString("description", "From Wikipedia, the free encyclopedia")
      val extract = data.getString("extract", "")
      val title = data.getString("title", query)
      val embed = EmbedBuilder()
        .setColor(ExerinityCorpus.Accent)
        .setDescription(s"# [$title](${urls.getString("page")})\n-# $description\n$extract")
        .setFooter(s"Wikibase item: ${data.getString("wikibase_item", "")} - Page ID: ${data.getInt("pageid", 0)} ")
      if !data.isNull("originalimage") then
        val thumb = data.getObject("originalimage").getString("source", "")
        if thumb.nonEmpty then embed.setThumbnail(thumb)
      event.getHook.editOriginalEmbeds(embed.build()).setComponents(row).queue()

  private def red(text: String) = EmbedBuilder().setColor(Color.RED).setDescription(text).build()
