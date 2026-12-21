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

object KickCommand extends SlashCommand:

  def name: String = "kick"

  def data =
    Commands
      .slash(name, "🟧 MODERATION: give someone the boot")
      .addOptions(
        OptionData(OptionType.USER, "user", "who?", true),
        OptionData(OptionType.STRING, "reason", "why?"),
        OptionData(OptionType.BOOLEAN, "silent", "don't DM the user about it (default: false)")
      )

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    if !event.isFromGuild then
      event
        .replyEmbeds(red("This command can only be used in a server I am in :no_entry:"))
        .setEphemeral(true)
        .queue()
      return
    val silent = Option(event.getOption("silent")).exists(_.getAsBoolean)
    event.deferReply().queue(
      _ =>
        val member = event.getMember
        val guild = event.getGuild
        if member == null || !member.hasPermission(Permission.KICK_MEMBERS) then
          event.getHook.editOriginalEmbeds(red("You do not have permission to kick people :no_entry:")).queue()
        else if !guild.getSelfMember.hasPermission(Permission.KICK_MEMBERS) then
          event.getHook.editOriginalEmbeds(red("I do not have permission to kick people :no_entry:")).queue()
        else
          val user = event.getOption("user").getAsUser
          if user.getId == event.getUser.getId then
            event.getHook.editOriginalEmbeds(red("You cannot kick yourself :no_entry:")).queue()
          else if user.getId == ctx.jda.getSelfUser.getId then
            event.getHook.editOriginalEmbeds(red("I cannot kick myself :no_entry:")).queue()
          else
            val userOpt = event.getOption("user")
            Option(userOpt.getAsMember) match
              case Some(gm) => kickMember(event, guild, user, gm, silent)
              case None =>
                guild.retrieveMember(user).queue(
                  gm => kickMember(event, guild, user, gm, silent),
                  _ =>
                    event.getHook
                      .editOriginalEmbeds(red("That user is not in this server :no_entry:"))
                      .queue()
                )
      ,
      _.printStackTrace()
    )

  private def kickMember(
      event: SlashCommandInteractionEvent,
      guild: net.dv8tion.jda.api.entities.Guild,
      user: net.dv8tion.jda.api.entities.User,
      target: net.dv8tion.jda.api.entities.Member,
      silent: Boolean
  ): Unit =
    val self = guild.getSelfMember
    val mod = event.getMember
    val botCannot = !self.canInteract(target)
    val modCannot = mod != null && !mod.canInteract(target)
    if botCannot || modCannot then
      event.getHook.editOriginalEmbeds(red("I cannot kick that user :no_entry:")).queue()
    else
      val reason = Option(event.getOption("reason")).map(_.getAsString).filter(_.nonEmpty)
      val kickReason = s"mod: ${event.getUser.getAsTag} | reason: ${reason.getOrElse("none given by mod")}"
      def kick(): Unit =
        target.kick().reason(kickReason).queue(
          _ =>
            val embed = EmbedBuilder()
              .setAuthor(event.getUser.getName, null, event.getUser.getEffectiveAvatarUrl)
              .setDescription(s"Kicked ${user.getAsMention} (${user.getAsTag} | ${user.getId})")
              .setColor(ExerinityCorpus.Accent)
            reason.foreach(r => embed.addField("Reason", r, false))
            if silent then embed.setFooter("The user was not notified, as per your request")
            event.getHook.editOriginalEmbeds(embed.build()).queue()
          ,
          _ => event.getHook.editOriginalEmbeds(red("I cannot kick that user :no_entry:")).queue()
        )
      if silent then kick()
      else
        val dm = EmbedBuilder()
          .setDescription(s"You've been kicked from **${guild.getName}** (${guild.getId})")
          .setColor(Color.RED)
          .addField(
            "Moderator",
            s"${event.getUser.getAsMention} (${event.getUser.getAsTag} | ${event.getUser.getId})",
            false
          )
          .setFooter("This bot does not handle appeals or communication with server staff")
        reason.foreach(r => dm.addField("Reason", r, false))
        user.openPrivateChannel().flatMap(_.sendMessageEmbeds(dm.build())).queue(_ => kick(), _ => kick())

  private def red(text: String) = EmbedBuilder().setColor(Color.RED).setDescription(text).build()
