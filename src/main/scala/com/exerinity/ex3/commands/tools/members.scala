package com.exerinity.ex3.commands.tools

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.build.Commands

import java.awt.Color

object MembersCommand extends SlashCommand:

  def name: String = "members"

  def data = Commands.slash(name, "🟩 TOOLS: get the amount of members in this guild")

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    if !event.isFromGuild then
      val embed = EmbedBuilder()
        .setColor(Color.RED)
        .setDescription("This command can only be used in a server I'm in :no_entry:")
        .build()
      event.replyEmbeds(embed).queue()
      return

    val guild = event.getGuild
    guild.loadMembers().onSuccess { members =>
      val total = members.size()
      val humans = members.stream().filter(m => !m.getUser.isBot).count()
      val bots = total - humans

      val humanPct = if total == 0 then 0.0 else (humans.toDouble / total) * 100
      val botPct = if total == 0 then 0.0 else (bots.toDouble / total) * 100

      val builder = EmbedBuilder()
        .setColor(ExerinityCorpus.Accent)
        .setTitle(s"Member count for ${guild.getName}")
      Option(guild.getIconUrl).foreach(builder.setThumbnail)
      builder
        .addField("Total members", s"$total", true)
        .addField("Hoomans", f"$humans ($humanPct%.1f%%)", true)
        .addField("Clankers", f"$bots ($botPct%.1f%%)", true)

      event.replyEmbeds(builder.build()).queue()
    }.onError(_.printStackTrace())
