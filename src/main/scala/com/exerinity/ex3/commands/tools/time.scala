package com.exerinity.ex3.commands.tools

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}

import java.time.{Instant, ZoneOffset}
import java.time.format.DateTimeFormatter
import java.util.Locale

object TimeCommand extends SlashCommand:

  def name: String = "time"

  def data =
    Commands
      .slash(name, "🟩 TOOLS: get the time of a timezone")
      .addOptions(
        OptionData(
          OptionType.INTEGER,
          "offset",
          "The offset, like GMT+2, GMT-9. Don't include \"GMT\" or \"UTC\".",
          false
        )
      )

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    val offset = Option(event.getOption("offset")).map(_.getAsInt).getOrElse(0)
    if offset < -12 || offset > 14 then
      val embed = EmbedBuilder()
        .setColor(java.awt.Color.RED)
        .setDescription("Offset must be between -12 and +14 :no_entry:")
        .build()
      event.replyEmbeds(embed).queue()
      return

    val shifted = Instant.now().plusSeconds(offset.toLong * 3600L)
    val zdt = shifted.atOffset(ZoneOffset.UTC)
    val hours = zdt.getHour
    val minutes = zdt.getMinute
    val ampm = if hours >= 12 then "pm" else "am"
    val formattedDate = DateTimeFormatter.ofPattern("EEEE, MMMM d, yyyy", Locale.US).format(zdt)

    val timeOfDay =
      if hours < 5 || (hours == 5 && minutes < 30) then "night"
      else if hours < 12 then "morning"
      else if hours < 17 then "afternoon"
      else if hours < 21 then "evening"
      else "night"

    val h12 = hours % 12
    val hour12 = if h12 == 0 then 12 else h12
    val clock12 = f"$hour12:$minutes%02d $ampm"
    val clock24 = f"$hours%02d:$minutes%02d"

    val embed = EmbedBuilder()
      .setTitle(formattedDate)
      .setAuthor(s"UTC${if offset >= 0 then "+" else ""}$offset", null, null)
      .setFooter(timeOfDay, null)
      .setColor(ExerinityCorpus.Accent)
      .addField("12-hour", s"```$clock12```", true)
      .addField("24-hour", s"```$clock24```", false)
      .build()

    event.replyEmbeds(embed).queue()
