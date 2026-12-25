package com.exerinity.ex3.commands.misc

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.discord.BotStats
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.build.Commands

object UptimeCommand extends SlashCommand:

  def name: String = "uptime"

  def data = Commands.slash(name, "🟥 MISC: get the uptime of the bot")

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    val botMs = ctx.botUptimeMs
    val processMs = System.currentTimeMillis() - ctx.processStartedAtMs
    val sysSeconds = BotStats.systemUptimeMs.orElse(0L) / 1000
    val load = String.join(" ", BotStats.loadAverages())

    val footer =
      s"Load average: $load\n" +
        "Bot uptime = How long since the bot connected to Discord\n" +
        "Process uptime = How long since the bot process was restarted\n" +
        "System uptime = How long the computer running this bot has been on for"

    val embed = EmbedBuilder()
      .setColor(ExerinityCorpus.Accent)
      .addField("Bot uptime", formatDurationMs(botMs), false)
      .addField("Process uptime", formatDurationMs(processMs), false)
      .addField("System uptime", formatDurationSeconds(sysSeconds), false)
      .setFooter(footer, null)
      .build()

    event.replyEmbeds(embed).queue()

  private def formatDurationMs(ms: Long): String =
    formatParts(ms / 1000 / 86400, (ms / 1000 / 3600) % 24, (ms / 1000 / 60) % 60, (ms / 1000) % 60)

  private def formatDurationSeconds(totalSeconds: Long): String =
    formatParts(totalSeconds / 86400, (totalSeconds / 3600) % 24, (totalSeconds / 60) % 60, totalSeconds % 60)

  private def formatParts(days: Long, hours: Long, minutes: Long, seconds: Long): String =
    s"${days}d ${hours}h ${minutes}m ${seconds}s"

