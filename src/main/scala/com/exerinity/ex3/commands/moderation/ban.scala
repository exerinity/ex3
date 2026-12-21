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
        if member == null || !member.hasPermission(Permission.BAN_MEMBERS) then
          event.getHook.editOriginalEmbeds(red("You do not have permission to ban people :no_entry:")).queue()
        else if !guild.getSelfMember.hasPermission(Permission.BAN_MEMBERS) then
          event.getHook.editOriginalEmbeds(red("I do not have permission to ban people :no_entry:")).queue()
        else
          val user = event.getOption("user").getAsUser
          val reason = Option(event.getOption("reason")).map(_.getAsString).filter(_.nonEmpty)
          if user.getId == event.getUser.getId then
            event.getHook.editOriginalEmbeds(red("You cannot ban yourself :no_entry:")).queue()
          else if user.getId == ctx.jda.getSelfUser.getId then
            event.getHook.editOriginalEmbeds(red("I cannot ban myself :no_entry:")).queue()
          else
            val banReason =
              s"mod: ${event.getUser.getName} (${event.getUser.getId}) | reason: ${reason.getOrElse("none given by mod")}"
            def banInGuild(gm: net.dv8tion.jda.api.entities.Member): Unit =
              val self = guild.getSelfMember
              val mod = event.getMember
              val botCannot = !self.canInteract(gm)
              val modCannot = mod != null && !mod.canInteract(gm)
              if botCannot || modCannot then
                event.getHook.editOriginalEmbeds(red("I cannot ban that user :no_entry:")).queue()
              else
                def ban(): Unit =
                  gm.ban(0, java.util.concurrent.TimeUnit.SECONDS).reason(banReason).queue(
                    _ => success(event, user, reason, silent),
                    _ => event.getHook.editOriginalEmbeds(red("I cannot ban that user :no_entry:")).queue()
                  )
                if silent then ban()
                else dmUser(user, guild, event, reason, () => ban())

            Option(event.getOption("user").getAsMember)
              .orElse(Option(guild.getMember(user))) match
              case Some(gm) => banInGuild(gm)
              case None =>
                guild.retrieveMember(user).queue(
                  banInGuild,
                  _ =>
                    guild.ban(user, 0, java.util.concurrent.TimeUnit.SECONDS).reason(banReason).queue(
                      _ => success(event, user, reason, silent),
                      _ => event.getHook.editOriginalEmbeds(red("I cannot ban that user :x:")).queue()
                    )
                )
      ,
      _.printStackTrace()
    )

  private def dmUser(
      user: net.dv8tion.jda.api.entities.User,
      guild: net.dv8tion.jda.api.entities.Guild,
      event: SlashCommandInteractionEvent,
      reason: Option[String],
      next: () => Unit
  ): Unit =
    val emb = EmbedBuilder()
      .setDescription(s"You've been banned from **${guild.getName}** (${guild.getId})")
      .setColor(Color.RED)
      .addField(
        "Moderator",
        s"${event.getUser.getAsMention} (${event.getUser.getAsTag} | ${event.getUser.getId})",
        false
      )
      .setFooter("This bot does not handle appeals or communication with server staff")
    reason.foreach(r => emb.addField("Reason", r, false))
    user.openPrivateChannel().flatMap(_.sendMessageEmbeds(emb.build())).queue(_ => next(), _ => next())

  private def success(
      event: SlashCommandInteractionEvent,
      user: net.dv8tion.jda.api.entities.User,
      reason: Option[String],
      silent: Boolean
  ): Unit =
    val embed = EmbedBuilder()
      .setAuthor(event.getUser.getName, null, event.getUser.getEffectiveAvatarUrl)
      .setDescription(s"Banned ${user.getAsMention} (${user.getAsTag} | ${user.getId})")
      .setImage("https://i.exerinity.com/ban.gif")
      .setColor(ExerinityCorpus.Accent)
    reason.foreach(r => embed.addField("Reason", r, false))
    if silent then embed.setFooter("The user was not notified, as per your request")
    event.getHook.editOriginalEmbeds(embed.build()).queue()

  private def red(text: String) = EmbedBuilder().setColor(Color.RED).setDescription(text).build()
