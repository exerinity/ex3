package com.exerinity.ex3.commands.misc

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.build.Commands

import java.time.Instant

object PingCommand extends SlashCommand:

  def name: String = "ping"

  def data = Commands.slash(name, "🟥 MISC: get the ping of the bot")

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    val start = Instant.now.toEpochMilli
    event.deferReply().queue(
      _ =>
        val rtt = Instant.now.toEpochMilli - start
        val apiPing = event.getJDA.getGatewayPing
        val embed = EmbedBuilder()
          .setColor(ExerinityCorpus.Accent)
          .setDescription(
            s"Message round-trip: **${rtt}ms**\nAPI latency: **${apiPing}ms**"
          )
          .build()
        event.getHook.editOriginalEmbeds(embed).queue()
      ,
      _.printStackTrace()
    )
