package com.exerinity.ex3.commands.moderation

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.Permission
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}

import java.awt.Color

object SlowmodeCommand extends SlashCommand:

  def name: String = "slowmode"

  def data =
    Commands
      .slash(name, "🟧 MODERATION: set the slowmode of a channel")
      .addOptions(
        OptionData(OptionType.INTEGER, "seconds", "set the slowmode duration in seconds (0 to disable)")
      )

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    if !event.isFromGuild then
      event
        .replyEmbeds(red("This command can only be used in a server :no_entry:"))
        .setEphemeral(true)
        .queue()
      return
    val channel = event.getChannel match
      case tc: net.dv8tion.jda.api.entities.channel.concrete.TextChannel => tc
      case tc: net.dv8tion.jda.api.entities.channel.concrete.NewsChannel =>
        event.replyEmbeds(red("Use this in a text channel :no_entry:")).queue()
        return
      case _ =>
        event.replyEmbeds(red("This command can only be used in a text channel :no_entry:")).queue()
        return
    val secondsOpt = Option(event.getOption("seconds")).map(_.getAsInt)
    secondsOpt match
      case None =>
        val current = channel.getSlowmode()
        if current == 0 then
          event
            .replyEmbeds(
              red("There is no slowmode, set one by providing a time to this command :x: ")
            )
            .queue()
        else
          event
            .replyEmbeds(
              EmbedBuilder().setColor(ExerinityCorpus.Accent).setDescription(formatDuration(current)).build()
            )
            .queue()
      case Some(seconds) =>
        val member = event.getMember
        val guild = event.getGuild
        if member == null || !member.hasPermission(Permission.MANAGE_CHANNEL) then
          event
            .replyEmbeds(red("You do not have permission to manage channels :no_entry:"))
            .queue()
        else if !guild.getSelfMember.hasPermission(Permission.MANAGE_CHANNEL) then
          event.replyEmbeds(red("I do not have permission to manage channels :no_entry:")).queue()
        else if seconds < 0 || seconds > 21600 then
          event.replyEmbeds(red("Must be between 0 and 21600 seconds :no_entry:")).queue()
        else
          channel.getManager.setSlowmode(seconds).queue(
            _ =>
              val desc =
                if seconds == 0 then "Slowmode is now disabled"
                else s"Slowmode is now set to ${formatDuration(seconds)}"
              event
                .replyEmbeds(EmbedBuilder().setColor(ExerinityCorpus.Accent).setDescription(desc).build())
                .queue()
            ,
            _ =>
              event
                .replyEmbeds(red("Failed to set slowmode :no_entry:"))
                .setEphemeral(true)
                .queue()
          )

  private def formatDuration(seconds: Int): String =
    if seconds < 60 then s"$seconds second${if seconds == 1 then "" else "s"}"
    else if seconds < 3600 then
      val minutes = seconds / 60
      s"$minutes minute${if minutes == 1 then "" else "s"}"
    else
      val hours = seconds / 3600.0
      val hres = f"$hours%.2f"
      s"$hres hour${if hres == "1.00" then "" else "s"}"

  private def red(text: String) = EmbedBuilder().setColor(Color.RED).setDescription(text).build()
