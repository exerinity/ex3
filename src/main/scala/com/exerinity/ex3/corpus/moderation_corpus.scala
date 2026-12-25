package com.exerinity.ex3.corpus

import com.exerinity.ex3.corpus.ReplyCorpus.fail
import net.dv8tion.jda.api.{EmbedBuilder, Permission}
import net.dv8tion.jda.api.entities.{Member, User}
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent

import java.awt.Color

object ModerationCorpus:

  val AppealsFooter: String = "This bot does not handle appeals or communication with server staff"

  def has_permission(event: SlashCommandInteractionEvent, permission: Permission, action: String): Boolean =
    val member = event.getMember
    if member == null || !member.hasPermission(permission) then
      fail(event, s"You do not have permission to $action :no_entry:")
      false
    else if !event.getGuild.getSelfMember.hasPermission(permission) then
      fail(event, s"I do not have permission to $action :no_entry:")
      false
    else true

  def valid_target(event: SlashCommandInteractionEvent, user_id: String, action: String): Boolean =
    if user_id == event.getUser.getId then
      fail(event, s"You cannot $action yourself :no_entry:")
      false
    else if user_id == event.getJDA.getSelfUser.getId then
      fail(event, s"I cannot $action myself :no_entry:")
      false
    else true

  def can_interact(event: SlashCommandInteractionEvent, target: Member): Boolean =
    val mod = event.getMember
    event.getGuild.getSelfMember.canInteract(target) && (mod == null || mod.canInteract(target))

  def audit_reason(event: SlashCommandInteractionEvent, reason: Option[String]): String =
    s"mod: ${event.getUser.getName} (${event.getUser.getId}) | reason: ${reason.getOrElse("none given by mod")}"

  def dm_embed(
      event: SlashCommandInteractionEvent,
      action: String,
      color: Color,
      footer: String,
      reason: Option[String] = None
  ): EmbedBuilder =
    val embed = EmbedBuilder()
      .setDescription(s"You've been $action from **${event.getGuild.getName}** (${event.getGuild.getId})")
      .setColor(color)
      .addField(
        "Moderator",
        s"${event.getUser.getAsMention} (${event.getUser.getAsTag} | ${event.getUser.getId})",
        false
      )
      .setFooter(footer)
    reason.foreach(r => embed.addField("Reason", r, false))
    embed

  def notify_then(user: User, embed: EmbedBuilder)(next: => Unit): Unit =
    user.openPrivateChannel().flatMap(_.sendMessageEmbeds(embed.build())).queue(_ => next, _ => next)

  def success_embed(
      event: SlashCommandInteractionEvent,
      text: String,
      silent: Boolean,
      reason: Option[String] = None
  ): EmbedBuilder =
    val embed = EmbedBuilder()
      .setAuthor(event.getUser.getName, null, event.getUser.getEffectiveAvatarUrl)
      .setDescription(text)
      .setColor(ExerinityCorpus.Accent)
    reason.foreach(r => embed.addField("Reason", r, false))
    if silent then embed.setFooter("The user was not notified, as per your request")
    embed
