package com.exerinity.ex3.commands.tools

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}

import java.awt.Color
import java.util.Calendar
import java.util.TimeZone

object ConvertTimezoneCommand extends SlashCommand:

  def name: String = "convert-timezone"

  def data =
    Commands
      .slash(name, "🟩 TOOLS: convert time between timezones")
      .addOptions(
        OptionData(OptionType.STRING, "time", "time to convert (e.g., 12:40pm)", true),
        OptionData(OptionType.STRING, "from", "base timezone (e.g., GMT+0 or UTC)", true),
        OptionData(OptionType.STRING, "to", "target timezone (e.g., GMT+11 or UTC)", true),
        OptionData(OptionType.BOOLEAN, "24hour", "whether to use 24-hour format (default: false)")
      )

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    val time = event.getOption("time").getAsString
    val fromValue = event.getOption("from").getAsString.toUpperCase
    val toValue = event.getOption("to").getAsString.toUpperCase
    val use24 = Option(event.getOption("24hour")).exists(_.getAsBoolean)
    def sanitize(tz: String) = if tz == "UTC" then "GMT+0" else tz
    val normFrom = sanitize(fromValue)
    val normTo = sanitize(toValue)
    if normFrom == normTo then
      event
        .replyEmbeds(
          EmbedBuilder()
            .setColor(Color.RED)
            .setDescription("The base and target timezones cannot be the same :no_entry:")
            .build()
        )
        .queue()
    else
      """^(\d{1,2}):(\d{2})(am|pm)$""".r.findFirstMatchIn(time) match
        case None => event.reply("Invalid format").setEphemeral(true).queue()
        case Some(m) =>
          var hour = m.group(1).toInt
          val minute = m.group(2).toInt
          val period = m.group(3).toLowerCase
          if period == "pm" && hour != 12 then hour += 12
          if period == "am" && hour == 12 then hour = 0
          val fromOff = """^GMT([+-]\d{1,2})$""".r.findFirstMatchIn(normFrom)
          val toOff = """^GMT([+-]\d{1,2})$""".r.findFirstMatchIn(normTo)
          (fromOff, toOff) match
            case (None, _) | (_, None) =>
              event
                .replyEmbeds(
                  EmbedBuilder()
                    .setColor(Color.RED)
                    .setDescription("Invalid timezone format; use GMT+/-n or UTC :no_entry:")
                    .build()
                )
                .queue()
            case (Some(fo), Some(to)) =>
              val fromOffset = fo.group(1).toInt
              val toOffset = to.group(1).toInt
              val baseCal = Calendar.getInstance(TimeZone.getTimeZone("UTC"))
              baseCal.set(Calendar.HOUR_OF_DAY, hour - fromOffset)
              baseCal.set(Calendar.MINUTE, minute)
              baseCal.set(Calendar.SECOND, 0)
              baseCal.set(Calendar.MILLISECOND, 0)
              val utcMs = baseCal.getTimeInMillis
              val targetCal = Calendar.getInstance(TimeZone.getTimeZone("UTC"))
              targetCal.setTimeInMillis(utcMs + (toOffset - fromOffset) * 3600L * 1000L)
              val dayNote =
                if targetCal.get(Calendar.DAY_OF_MONTH) != baseCal.get(Calendar.DAY_OF_MONTH) then
                  if targetCal.getTimeInMillis > baseCal.getTimeInMillis then " the next day"
                  else " the previous day"
                else ""
              val h24 = targetCal.get(Calendar.HOUR_OF_DAY)
              val hours = if use24 then h24 else if h24 % 12 == 0 then 12 else h24 % 12
              val minutes = f"${targetCal.get(Calendar.MINUTE)}%02d"
              val apm = if use24 then "" else if h24 >= 12 then "PM" else "AM"
              val finalTime = s"$hours:$minutes $apm".trim
              val embed = EmbedBuilder()
                .setTitle(finalTime)
                .setDescription(
                  s"**${time.toUpperCase}** in **$fromValue** is **$finalTime$dayNote** in **$toValue**"
                )
                .setColor(ExerinityCorpus.Accent)
                .build()
              event.replyEmbeds(embed).queue()
