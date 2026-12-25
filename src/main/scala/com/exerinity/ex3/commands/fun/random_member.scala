package com.exerinity.ex3.commands.`fun`

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.corpus.GuardCorpus.require_guild
import com.exerinity.ex3.corpus.OptionCorpus.flag
import com.exerinity.ex3.corpus.ReplyCorpus.deny
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}

import java.util.EnumSet
import net.dv8tion.jda.api.entities.Message
import scala.jdk.CollectionConverters._

object RandomMemberCommand extends SlashCommand:

  def name: String = "random-member"

  def data =
    Commands
      .slash(name, "🟨 FUN: pick someone completely random")
      .addOptions(OptionData(OptionType.BOOLEAN, "bots", "include bots", false))

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    if !require_guild(event) then return
    val includeBots = flag(event, "bots")
    val guild = event.getGuild
    guild.loadMembers().onSuccess { _ =>
      val members = guild.getMembers.asScala.toSeq
      val humans = members.filterNot(_.getUser.isBot)
      if humans.isEmpty then deny(event, "No members found :no_entry:")
      else
        val pick =
          if includeBots && members.nonEmpty then members(scala.util.Random.nextInt(members.size))
          else humans(scala.util.Random.nextInt(humans.size))
        val embed = EmbedBuilder().setDescription(pick.getAsMention).setColor(ExerinityCorpus.Accent).build()
        event
          .replyEmbeds(embed)
          .setAllowedMentions(EnumSet.of(Message.MentionType.USER))
          .queue()
    }.onError(_ => deny(event, "No members found :no_entry:"))
