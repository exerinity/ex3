package com.exerinity.ex3.commands.`fun`

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}

import java.awt.Color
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
    if !event.isFromGuild then
      event
        .replyEmbeds(red("This command can only be used in a server I'm in :no_entry:"))
        .setEphemeral(true)
        .queue()
      return
    val includeBots = Option(event.getOption("bots")).exists(_.getAsBoolean)
    val guild = event.getGuild
    guild.loadMembers().onSuccess { _ =>
      val members = guild.getMembers.asScala.toSeq
      val humans = members.filterNot(_.getUser.isBot)
      if humans.isEmpty then
        event.replyEmbeds(red("No members found :no_entry:")).queue()
      else
        val pick =
          if includeBots && members.nonEmpty then members(scala.util.Random.nextInt(members.size))
          else humans(scala.util.Random.nextInt(humans.size))
        val embed = EmbedBuilder().setDescription(pick.getAsMention).setColor(new Color(0x4a, 0x29, 0xc2)).build()
        event
          .replyEmbeds(embed)
          .setAllowedMentions(EnumSet.of(Message.MentionType.USER))
          .queue()
    }.onError(_ => event.replyEmbeds(red("No members found :no_entry:")).queue())

  private def red(text: String) = EmbedBuilder().setColor(Color.RED).setDescription(text).build()
