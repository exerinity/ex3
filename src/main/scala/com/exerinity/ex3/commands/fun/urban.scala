package com.exerinity.ex3.commands.`fun`

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.services.HttpJson
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}
import net.dv8tion.jda.api.interactions.components.buttons.Button
import net.dv8tion.jda.api.interactions.components.ActionRow
import net.dv8tion.jda.api.utils.data.DataObject

import java.awt.Color
import java.net.URLEncoder
import java.nio.charset.StandardCharsets

object UrbanCommand extends SlashCommand:

  def name: String = "urban"

  def data =
    Commands
      .slash(name, "🟨 FUN: get a word from the urban dictionary")
      .addOptions(
        OptionData(OptionType.STRING, "word", "the word", true),
        OptionData(OptionType.BOOLEAN, "ephemeral", "to reply as \"only you can see this message\"")
      )

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    val query = event.getOption("word").getAsString
    val eph = Option(event.getOption("ephemeral")).exists(_.getAsBoolean)
    val enc = URLEncoder.encode(query, StandardCharsets.UTF_8)
    event.deferReply(eph).queue(
      _ =>
        try
          val data = DataObject.fromJson(HttpJson.get(s"https://api.urbandictionary.com/v0/define?term=$enc").body())
          val list = data.getArray("list")
          if list == null || list.isEmpty then
            event.getHook.editOriginalEmbeds(red("No results found")).queue()
          else
            val entry = list.getObject(0)
            val embed = EmbedBuilder()
              .setColor(ExerinityCorpus.Accent)
              .setTitle(entry.getString("word", query))
              .setDescription(linkify(entry.getString("definition", "No definition available"), 2048))
              .setFooter(
                s"👍 ${entry.getInt("thumbs_up", 0)} | 👎 ${entry.getInt("thumbs_down", 0)} | Author: ${entry.getString("author", "Unknown")}"
              )
            val example = entry.getString("example", "")
            if example.nonEmpty then embed.addField("Example", linkify(example, 1024), false)
            val permalink = entry.getString("permalink", "")
            val components =
              if permalink.nonEmpty then
                Seq(ActionRow.of(Button.link(permalink, "View")))
              else Seq.empty
            event.getHook.editOriginalEmbeds(embed.build()).setComponents(components*).queue()
        catch
          case _: Throwable =>
            event.getHook.editOriginalEmbeds(red("Failed to search")).queue()
      ,
      _.printStackTrace()
    )

  private def linkify(text: String, maxLen: Int): String =
    val base = "https://www.urbandictionary.com/define.php?term="
    val ellipsis = "..."
    var out = ""
    var i = 0
    while i < text.length && out.length < maxLen do
      if text(i) == '[' then
        val close = text.indexOf(']', i + 1)
        if close != -1 then
          val term = text.substring(i + 1, close)
          val url = base + URLEncoder.encode(term.replace("\n", " ").trim, StandardCharsets.UTF_8).replace("%20", "+")
          val link = s"[$term]($url)"
          if out.length + link.length <= maxLen then
            out += link
            i = close + 1
          else i = text.length
        else
          if out.length + 1 <= maxLen then
            out += text(i)
            i += 1
          else i = text.length
      else if out.length + 1 <= maxLen then
        out += text(i)
        i += 1
      else i = text.length
    if i < text.length && maxLen > 0 then
      if maxLen >= ellipsis.length then
        if out.length > maxLen - ellipsis.length then out = out.take(maxLen - ellipsis.length)
        out += ellipsis
      else out = out.take(maxLen)
    out

  private def red(text: String) = EmbedBuilder().setColor(Color.RED).setDescription(text).build()
