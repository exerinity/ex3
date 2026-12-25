package com.exerinity.ex3.commands.misc

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.discord.BotStats
import com.exerinity.ex3.corpus.{CommandCorpus, LinkCorpus}
import com.exerinity.ex3.corpus.TextCorpus.clip
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.build.Commands

import java.time.{Instant, ZoneId}
import java.util.Locale
import scala.jdk.CollectionConverters.*
import scala.jdk.OptionConverters.*

object StatsCommand extends SlashCommand:

  def name: String = "stats"

  def data = Commands.slash(name, "🟥 MISC: get current system stats")

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    val jda = event.getJDA
    val version = BotStats.version
    val heap = BotStats.heapMb
    val ping = jda.getGatewayPing
    val guilds = jda.getGuilds.size()
    val clientId = jda.getSelfUser.getId
    val load = BotStats.loadAverages().asScala.mkString(" ")
    val osInfo = sys.props.getOrElse("os.name", "unknown") + " " + sys.props.getOrElse("os.version", "")

    val processUptimeMs = System.currentTimeMillis() - ctx.processStartedAtMs
    val discordUptimeMs = ctx.botUptimeMs
    val systemUptime =
      BotStats.systemUptimeMs.toScala.map(BotStats.uptimeSentence).getOrElse("n/a")

    val serverTime =
      Instant.now().atZone(ZoneId.systemDefault()).format(
        java.time.format.DateTimeFormatter.ofLocalizedDateTime(
          java.time.format.FormatStyle.MEDIUM
        ).withLocale(Locale.getDefault)
      )

    val cpuUsage = BotStats.processCpuUsagePercent.toScala.map(p => s"$p%").getOrElse("n/a")
    val heapMax =
      if heap.max > 0 then s"${heap.max}MB" else "unbounded"

    val embed = EmbedBuilder()
      .setColor(ExerinityCorpus.Accent)
      .addField("CPU", clip(BotStats.cpuModel, 250), false)
      .addField("CPU usage", cpuUsage, true)
      .addField(
        "Heap",
        s"Used: ${heap.used}MB\nMax: $heapMax\nCommitted: ${heap.committed}MB",
        true
      )
      .addField("Server time", serverTime, true)
      .addField("Websocket ping", s"${ping}ms", true)
      .addField("Connection", jda.getStatus.name, true)
      .addField(
        "Servers",
        s"[**${BotStats.formatCount(guilds)}**](${LinkCorpus.invite(clientId)})",
        true
      )
      .addField(
        "Commands registered",
        s"Slash: ${CommandCorpus.slashCommands.size}\nContext: ${CommandCorpus.contextCommands.size}",
        true
      )
      .addField(
        "Commands executed",
        s"Since ready: ${BotStats.formatCount(ctx.sessionExecs.get())}\nIn total: ${BotStats.formatCount(ctx.execCounter.total)}",
        true
      )
      .addField("JVM", s"${sys.props.getOrElse("java.version", "?")}\n${BotStats.jvmRuntime}", false)
      .addField("Java", Runtime.version.feature.toString, true)
      .addField("Scala", BotStats.scalaVersion, true)
      .addField("JDA", net.dv8tion.jda.api.JDAInfo.VERSION, true)
      .addField("Operating system", osInfo, true)
      .addField("ex3 version", s"v${version.number} (${version.misc.toLowerCase(Locale.ROOT)})", true)
      .addField(
        "Totals",
        s"Members: ${BotStats.formatCount(BotStats.member_count(jda))}\nChannels: ${BotStats.formatCount(jda.getTextChannels.asScala.size + jda.getVoiceChannels.asScala.size)}",
        true
      )
      .setFooter(
        s"""Load average: $load
           |Process uptime: ${BotStats.uptimeSentence(processUptimeMs)}
           |Discord uptime: ${BotStats.uptimeSentence(discordUptimeMs)}
           |System uptime: $systemUptime""".stripMargin,
        null
      )
      .build()

    event.replyEmbeds(embed).queue()
