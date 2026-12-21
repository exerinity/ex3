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

object UnbanCommand extends SlashCommand:

  private val inviteUrl =
    "https://discord.com/oauth2/authorize?client_id=757780137449226272"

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
    if !event.isFromGuild then
      event
        .reply(
          s":x: This command can only be used in a server that I'm in. [Invite me?]($inviteUrl)"
        )
        .queue()
      return
    val silent = Option(event.getOption("silent")).exists(_.getAsBoolean)
    event.deferReply().queue(
      _ =>
        val member = event.getMember
        val guild = event.getGuild
        if member == null || !member.hasPermission(Permission.BAN_MEMBERS) then
          event.getHook
            .editOriginalEmbeds(red("You do not have permission to (un)ban people :no_entry:"))
            .queue()
        else if !guild.getSelfMember.hasPermission(Permission.BAN_MEMBERS) then
          event.getHook
            .editOriginalEmbeds(red("I do not have permission to (un)ban people :no_entry:"))
            .queue()
        else
          val userId = event.getOption("userid").getAsString
          if userId == event.getUser.getId then
            event.getHook.editOriginalEmbeds(red("You cannot unban yourself :no_entry:")).queue()
          else if userId == ctx.jda.getSelfUser.getId then
            event.getHook.editOriginalEmbeds(red("No")).queue()
          else
            guild.retrieveBan(net.dv8tion.jda.api.entities.UserSnowflake.fromId(userId)).queue(
              ban =>
                val reason =
                  Option(event.getOption("reason")).map(_.getAsString).getOrElse("null")
                val unbanReason =
                  s"mod: ${event.getUser.getAsTag} (${event.getUser.getId}) | reason: $reason"
                guild.unban(net.dv8tion.jda.api.entities.UserSnowflake.fromId(userId)).reason(unbanReason).queue(
                  _ =>
                    if !silent then
                      ctx.jda.retrieveUserById(userId).queue(
                        user =>
                          val dm = EmbedBuilder()
                            .setDescription(s"You've been unbanned from **${guild.getName}** (${guild.getId})")
                            .addField(
                              "Moderator",
                              s"${event.getUser.getAsMention} (${event.getUser.getAsTag} | ${event.getUser.getId})",
                              false
                            )
                            .setColor(Color.GREEN)
                            .setFooter("No I don't have an invite link for you")
                          user.openPrivateChannel().queue(ch => ch.sendMessageEmbeds(dm.build()).queue(), _ => ())
                        ,
                        _ => ()
                      )
                    val embed = EmbedBuilder()
                      .setAuthor(event.getUser.getName, null, event.getUser.getEffectiveAvatarUrl)
                      .setDescription(s"Unbanned <@$userId> ($userId)")
                      .setColor(ExerinityCorpus.Accent)
                    if silent then embed.setFooter("The user was not notified, as per your request")
                    event.getHook.editOriginalEmbeds(embed.build()).queue()
                  ,
                  _ =>
                    event.getHook.editOriginalEmbeds(red("I cannot unban that user :no_entry:")).queue()
                )
              ,
              _ =>
                event.getHook.editOriginalEmbeds(red("That user is not banned :no_entry:")).queue()
            )
      ,
      _.printStackTrace()
    )

  private def red(text: String) = EmbedBuilder().setColor(Color.RED).setDescription(text).build()
