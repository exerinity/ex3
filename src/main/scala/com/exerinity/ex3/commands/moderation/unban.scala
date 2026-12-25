package com.exerinity.ex3.commands.moderation

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.GuardCorpus.require_guild_or_invite
import com.exerinity.ex3.corpus.ModerationCorpus.*
import com.exerinity.ex3.corpus.OptionCorpus.{flag, opt_text}
import com.exerinity.ex3.corpus.ReplyCorpus.{defer, fail}
import net.dv8tion.jda.api.Permission
import net.dv8tion.jda.api.entities.UserSnowflake
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}

import java.awt.Color

object UnbanCommand extends SlashCommand:

  def name: String = "unban"

  def data =
    Commands
      .slash(name, "🟧 MODERATION: unban someone from the server")
      .addOptions(
        OptionData(OptionType.STRING, "userid", "user ID of the banned person", true),
        OptionData(OptionType.STRING, "reason", "why?"),
        OptionData(OptionType.BOOLEAN, "silent", "don't DM the user about it (default: false)")
      )

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    if !require_guild_or_invite(event) then return
    defer(event, ctx) {
      val userId = event.getOption("userid").getAsString
      if has_permission(event, Permission.BAN_MEMBERS, "(un)ban people") then
        if userId == ctx.jda.getSelfUser.getId then fail(event, "No")
        else if valid_target(event, userId, "unban") then unban(event, ctx, UserSnowflake.fromId(userId))
    }

  private def unban(event: SlashCommandInteractionEvent, ctx: Corpus, target: UserSnowflake): Unit =
    val guild = event.getGuild
    val silent = flag(event, "silent")
    guild.retrieveBan(target).queue(
      _ =>
        guild.unban(target).reason(audit_reason(event, opt_text(event, "reason"))).queue(
          _ =>
            if !silent then
              val dm = dm_embed(event, "unbanned", Color.GREEN, "No I don't have an invite link for you")
              ctx.jda.retrieveUserById(target.getId).queue(user => notify_then(user, dm)(()), _ => ())
            val embed = success_embed(event, s"Unbanned ${target.getAsMention} (${target.getId})", silent)
            event.getHook.editOriginalEmbeds(embed.build()).queue()
          ,
          _ => fail(event, "I cannot unban that user :no_entry:")
        )
      ,
      _ => fail(event, "That user is not banned :no_entry:")
    )
