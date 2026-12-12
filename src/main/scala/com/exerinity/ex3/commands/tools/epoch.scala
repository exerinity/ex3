package com.exerinity.ex3.commands.tools

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}

import java.time.{LocalDateTime, ZoneOffset}

object EpochCommand extends SlashCommand:

  def name: String = "epoch"

  def data =
    Commands
      .slash(name, "🟩 TOOLS: get the epoch timestamp of a UTC date and time")
      .addOptions(
        OptionData(OptionType.INTEGER, "day", "the date of the month", true).setMinValue(1).setMaxValue(31),
        OptionData(OptionType.STRING, "month", "the month", true)
          .addChoice("January (1)", "1")
          .addChoice("February (2)", "2")
          .addChoice("March (3)", "3")
          .addChoice("April (4)", "4")
          .addChoice("May (5)", "5")
          .addChoice("June (6)", "6")
          .addChoice("July (7)", "7")
          .addChoice("August (8)", "8")
          .addChoice("September (9)", "9")
          .addChoice("October (10)", "10")
          .addChoice("November (11)", "11")
          .addChoice("December (12)", "12"),
        OptionData(OptionType.INTEGER, "year", "the year", true),
        OptionData(OptionType.INTEGER, "hour", "hour in UTC, 24-hour time (default 0)", false)
          .setMinValue(0)
          .setMaxValue(23),
        OptionData(OptionType.INTEGER, "minute", "minute (default 0)", false).setMinValue(0).setMaxValue(59),
        OptionData(OptionType.INTEGER, "second", "second (default 0)", false).setMinValue(0).setMaxValue(59)
      )

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    val day = event.getOption("day").getAsInt
    val month = event.getOption("month").getAsString.toInt
    val year = event.getOption("year").getAsInt
    val hour = Option(event.getOption("hour")).map(_.getAsInt).getOrElse(0)
    val minute = Option(event.getOption("minute")).map(_.getAsInt).getOrElse(0)
    val second = Option(event.getOption("second")).map(_.getAsInt).getOrElse(0)

    val date =
      try Some(LocalDateTime.of(year, month, day, hour, minute, second))
      catch case _: Exception => None

    date match
      case None =>
        val embed = EmbedBuilder().setColor(java.awt.Color.RED).setDescription("Invalid date :no_entry:").build()
        event.replyEmbeds(embed).queue()
      case Some(validDate) =>
        val epoch = validDate.toEpochSecond(ZoneOffset.UTC)
        val embed = EmbedBuilder()
          .setColor(ExerinityCorpus.Accent)
          .setTitle(epoch.toString)
          .setDescription(s"<t:$epoch:F>\n<t:$epoch:R>")
          .build()
        event.replyEmbeds(embed).queue()
