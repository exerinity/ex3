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
import net.dv8tion.jda.api.requests.restaction.AuditableRestAction

import java.awt.Color
import java.util.concurrent.TimeUnit

object BanCommand extends SlashCommand:

  def name: String = "ban"

  def data =
    Commands
      .slash(name, "🟧 MODERATION: bring out the ban hammer")
      .addOptions(
        OptionData(OptionType.USER, "user", "who?", true),
        OptionData(OptionType.STRING, "reason", "why?"),
        OptionData(OptionType.BOOLEAN, "silent", "don't DM the user about it (default: false)")
      )

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    if !require_guild(event) then return
    defer(event, ctx) {
      val user = event.getOption("user").getAsUser
      if has_permission(event, Permission.BAN_MEMBERS, "ban people") && valid_target(event, user.getId, "ban") then
        ban(event, user)
    }

  private def ban(event: SlashCommandInteractionEvent, user: User): Unit =
    val guild = event.getGuild
    val silent = flag(event, "silent")
    val reason = opt_text(event, "reason")

    def run(action: AuditableRestAction[Void]): Unit =
      action.reason(audit_reason(event, reason)).queue(
        _ =>
          val embed = success_embed(
            event,
            s"Banned ${user.getAsMention} (${user.getAsTag} | ${user.getId})",
            silent,
            reason
          ).setImage("https://i.exerinity.com/ban.gif")
          event.getHook.editOriginalEmbeds(embed.build()).queue()
        ,
        _ => fail(event, "I cannot ban that user :no_entry:")
      )

    def banMember(target: Member): Unit =
      if !can_interact(event, target) then fail(event, "I cannot ban that user :no_entry:")
      else if silent then run(target.ban(0, TimeUnit.SECONDS))
      else
        notify_then(user, dm_embed(event, "banned", Color.RED, AppealsFooter, reason)) {
          run(target.ban(0, TimeUnit.SECONDS))
        }

    Option(event.getOption("user").getAsMember).orElse(Option(guild.getMember(user))) match
      case Some(target) => banMember(target)
      case None =>
        guild.retrieveMember(user).queue(
          target => banMember(target),
          _ => run(guild.ban(user, 0, TimeUnit.SECONDS))
        )
