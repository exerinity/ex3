package com.exerinity.ex3.commands.misc

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}

import java.time.Instant
import java.time.ZoneOffset

object DaysLeftOfTheYearCommand extends SlashCommand:

  def name: String = "days-left-of-the-year"

  def data =
    Commands
      .slash(name, "🟥 MISC: how many days are left of the year")
      .addOptions(
        OptionData(
          OptionType.INTEGER,
          "timezone",
          "the offset to calculate from, e.g., -5 for ET, +11 for AEDT",
          false
        )
      )

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    val offsetHours = Option(event.getOption("timezone")).map(_.getAsInt).getOrElse(0)
    val now = Instant.now().plusSeconds(offsetHours.toLong * 3600L)

    val year = now.atOffset(ZoneOffset.UTC).getYear
    val nextYearStart = Instant.parse(f"${year + 1}-01-01T00:00:00Z")
    val yearStart = Instant.parse(f"$year-01-01T00:00:00Z")

    val remainingMs = nextYearStart.toEpochMilli - now.toEpochMilli
    val days = remainingMs / (1000L * 60 * 60 * 24)

    val d = remainingMs / (1000L * 60 * 60 * 24)
    val h = (remainingMs / (1000L * 60 * 60)) % 24
    val m = (remainingMs / (1000L * 60)) % 60
    val s = (remainingMs / 1000L) % 60
    val formatted = f"$d%d:$h%02d:$m%02d:$s%02d"

    val totalMs = nextYearStart.toEpochMilli - yearStart.toEpochMilli
    val passedMs = now.toEpochMilli - yearStart.toEpochMilli
    val percent = if totalMs > 0 then (passedMs.toDouble / totalMs) * 100 else 0.0

    val embed = EmbedBuilder()
      .setColor(ExerinityCorpus.Accent)
      .setTitle(s"$days days")
      .setDescription(
        f"Time left: **$formatted**\nPercentage of the year passed: **$percent%.2f%%**"
      )
      .build()

    event.replyEmbeds(embed).queue()
