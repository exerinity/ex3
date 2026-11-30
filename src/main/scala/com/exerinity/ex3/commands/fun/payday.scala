package com.exerinity.ex3.commands.`fun`

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.services.HttpJson
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}

import java.awt.Color
import java.net.URLEncoder
import java.nio.charset.StandardCharsets

object PaydayCommand extends SlashCommand:

  def name: String = "payday"

  def data =
    Commands
      .slash(name, "🟨 FUN: fetch Payday 2 player stats by Steam ID")
      .addOptions(OptionData(OptionType.STRING, "steamid", "The Steam ID of the player", true))

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    val steamid = event.getOption("steamid").getAsString
    if steamid.isBlank then
      event.replyEmbeds(red("No results :no_entry:")).setEphemeral(true).queue()
    else
      event.deferReply().queue(
        _ =>
          try
            val body =
              s"steamid=${URLEncoder.encode(steamid, StandardCharsets.UTF_8)}&windowname=fbiwindowspawn26"
            val html = HttpJson
              .postForm(
                "https://fbi.paydaythegame.com/datafeed/datafeed-steamaccountinfo.php",
                body
              )
              .body()
            val level = extractAfter(html, "Level:")
            val name = extractTitle(html)
            val time = extractAfter(html, "Time Spent Heisting:")
            val link = extractInputValue(html)
            val embed = EmbedBuilder()
              .setTitle(name.getOrElse("Unknown"))
              .setColor(ExerinityCorpus.Accent)
              .setUrl(link.getOrElse(null))
              .addField("Level", level.getOrElse("Unknown"), true)
              .addField("Time Spent Heisting", time.getOrElse("Unknown"), true)
              .setFooter(
                "This is a short summary of the data (I couldn't scrape much more). For more information, click the link."
              )
              .build()
            event.getHook.editOriginalEmbeds(embed).queue()
          catch
            case _: Throwable =>
              event.getHook.editOriginalEmbeds(red("No results or parsing error :no_entry:")).queue()
        ,
        _.printStackTrace()
      )

  private def extractAfter(html: String, label: String): Option[String] =
    val idx = html.indexOf(label)
    if idx < 0 then None
    else
      val start = idx + label.length
      val slice = html.substring(start, math.min(start + 200, html.length))
      val trimmed = slice.takeWhile(c => c != '<' && c != '\n').trim
      if trimmed.isEmpty then None else Some(trimmed)

  private def extractTitle(html: String): Option[String] =
    val marker = "fbiwindowcontentboxinnertitle1"
    val idx = html.indexOf(marker)
    if idx < 0 then None
    else
      val after = html.substring(idx)
      val open = after.indexOf('>')
      val close = after.indexOf("</", open)
      if open < 0 || close < 0 then None
      else
        Some(
          after
            .substring(open + 1, close)
            .replace("Armor and Equipment known to be used by the suspect", "")
            .replace("Heist DataWeapon Statistics", "")
            .trim
        )

  private def extractInputValue(html: String): Option[String] =
    val marker = "fbipermalink"
    val idx = html.indexOf(marker)
    if idx < 0 then None
    else
      val slice = html.substring(idx, math.min(idx + 500, html.length))
      val valueIdx = slice.indexOf("value=\"")
      if valueIdx < 0 then None
      else
        val start = valueIdx + 7
        val end = slice.indexOf('"', start)
        if end < 0 then None else Some(slice.substring(start, end))

  private def red(text: String) = EmbedBuilder().setColor(Color.RED).setDescription(text).build()
