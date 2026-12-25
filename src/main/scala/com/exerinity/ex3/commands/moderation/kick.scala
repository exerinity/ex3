package com.exerinity.ex3.commands.moderation

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.GuardCorpus.require_guild
import com.exerinity.ex3.corpus.ModerationCorpus.*
import com.exerinity.ex3.corpus.OptionCorpus.{flag, opt_text}
import com.exerinity.ex3.corpus.ReplyCorpus.{defer, fail}
import net.dv8tion.jda.api.Permission
import net.dv8tion.jda.api.entities.{Member, User}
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
    if !require_guild(event) then return
    defer(event, ctx) {
      val user = event.getOption("user").getAsUser
      if has_permission(event, Permission.KICK_MEMBERS, "kick people") && valid_target(event, user.getId, "kick") then
        Option(event.getOption("user").getAsMember) match
          case Some(target) => kickMember(event, user, target)
          case None =>
            event.getGuild.retrieveMember(user).queue(
              target => kickMember(event, user, target),
              _ => fail(event, "That user is not in this server :no_entry:")
            )
    }

  private def kickMember(event: SlashCommandInteractionEvent, user: User, target: Member): Unit =
    val silent = flag(event, "silent")
    val reason = opt_text(event, "reason")
    def kick(): Unit =
      target.kick().reason(audit_reason(event, reason)).queue(
        _ =>
          val embed = success_embed(
            event,
            s"Kicked ${user.getAsMention} (${user.getAsTag} | ${user.getId})",
            silent,
            reason
          )
          event.getHook.editOriginalEmbeds(embed.build()).queue()
        ,
        _ => fail(event, "I cannot kick that user :no_entry:")
      )
    if !can_interact(event, target) then fail(event, "I cannot kick that user :no_entry:")
    else if silent then kick()
    else notify_then(user, dm_embed(event, "kicked", Color.RED, AppealsFooter, reason))(kick())
