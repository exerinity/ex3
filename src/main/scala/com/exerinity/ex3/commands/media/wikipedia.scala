package com.exerinity.ex3.commands.media

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.corpus.ReplyCorpus.{defer, no_results}
import com.exerinity.ex3.services.{HttpJson, UrlCodec}
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}
import net.dv8tion.jda.api.interactions.components.ActionRow
import net.dv8tion.jda.api.interactions.components.buttons.Button
import net.dv8tion.jda.api.utils.data.DataObject

object WikipediaCommand extends SlashCommand:

  def name: String = "wikipedia"

  def data =
    Commands
      .slash(name, "🟪 MEDIA: get a snippet of a wikipedia article")
      .addOptions(OptionData(OptionType.STRING, "query", "query to search", true))

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    val query = event.getOption("query").getAsString
    defer(event, ctx, "No articles found :no_entry:")(search(event, query, UrlCodec.encode_path(query)))

  private def search(event: SlashCommandInteractionEvent, query: String, enc: String): Unit =
    val data =
      DataObject.fromJson(HttpJson.get(s"https://en.wikipedia.org/api/rest_v1/page/summary/$enc").body())
    val pageType = data.getString("type", "")
    if pageType == "https://mediawiki.org/wiki/HyperSwitch/errors/not_found" then no_results(event)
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
