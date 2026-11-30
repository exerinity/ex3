package com.exerinity.ex3.commands.misc

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}

import java.time.{LocalDate, ZoneOffset}
import java.time.temporal.ChronoUnit

object DaysCommand extends SlashCommand:

  def name: String = "days"

  def data =
    Commands
      .slash(name, "🟥 MISC: how many days until or from a specified date")
      .addOptions(
        OptionData(OptionType.INTEGER, "day", "The date of the month", true).setMinValue(1).setMaxValue(31),
        OptionData(OptionType.STRING, "month", "The month", true)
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
        OptionData(OptionType.INTEGER, "year", "The year (If not provided, current year)", false)
      )

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    val day = event.getOption("day").getAsInt
    val month = event.getOption("month").getAsString.toInt
    val year = Option(event.getOption("year")).map(_.getAsInt).getOrElse(LocalDate.now(ZoneOffset.UTC).getYear)

    val today = LocalDate.now(ZoneOffset.UTC)
    val target =
      try LocalDate.of(year, month, day)
      catch case _: Exception => null

    if target == null || target.getDayOfMonth != day || target.getMonthValue != month then
      val embed = EmbedBuilder().setColor(java.awt.Color.RED).setDescription("Invalid date").build()
      event.replyEmbeds(embed).queue()
      return

    if target == today then
      val embed = EmbedBuilder().setColor(java.awt.Color.YELLOW).setDescription("That's today").build()
      event.replyEmbeds(embed).queue()
      return

    val future = target.isAfter(today)
    val absDays = math.abs(ChronoUnit.DAYS.between(today, target))
    val absMillis = math.abs(java.time.Duration.between(today.atStartOfDay(ZoneOffset.UTC), target.atStartOfDay(ZoneOffset.UTC)).toMillis)

    def clean(n: Long): String =
      f"$n%,d"

    val weeks = absDays / 7
    val months = (absDays / 30.42).toLong
    val years = (absDays / 365.2425).toLong
    val hours = absMillis / (1000 * 60 * 60)
    val minutes = absMillis / (1000 * 60)
    val seconds = absMillis / 1000

    val response = Seq(
      s"${clean(absDays)} days",
      s"${clean(weeks)} weeks",
      s"${clean(months)} months",
      s"${clean(years)} years",
      s"~${clean(hours)} hours",
      s"~${clean(minutes)} minutes",
      s"~${clean(seconds)} seconds"
    ).mkString(", ")

    val direction = if future then "until" else "since"
    val finalDate = s"$month/$day/$year"

    val embed = EmbedBuilder()
      .setColor(ExerinityCorpus.Accent)
      .setTitle(s"Time $direction $finalDate")
      .setDescription(response)
      .setFooter(
        "the tilde (~) means approximate, and the bot uses UTC time to calculate",
        null
      )
      .build()

    event.replyEmbeds(embed).queue()
