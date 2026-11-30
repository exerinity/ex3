package com.exerinity.ex3.commands.tools

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.services.{ComponentSessions, DurationMs}
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.events.interaction.component.ButtonInteractionEvent
import net.dv8tion.jda.api.interactions.components.buttons.Button
import net.dv8tion.jda.api.interactions.components.ActionRow
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}

import java.awt.Color
import java.time.Instant
import java.util.concurrent.Executors
import java.util.concurrent.TimeUnit

object RemindCommand extends SlashCommand:

  private val scheduler = Executors.newSingleThreadScheduledExecutor()
  private val inviteUrl =
    "https://discord.com/oauth2/authorize?client_id=757780137449226272"

  def name: String = "remind"

  def data =
    Commands
      .slash(name, "🟩 TOOLS: set a reminder")
      .addOptions(
        OptionData(OptionType.STRING, "time", "when to remind you? (e.g. 10s, 5m, 2h, 1d)", true),
        OptionData(OptionType.STRING, "message", "what should I remind you about?", true)
      )

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    if !event.isFromGuild then
      event
        .reply(
          s":x: This command can only be used in a server that I'm in. [Invite me?]($inviteUrl)"
        )
        .queue()
      return
    val timeInput = event.getOption("time").getAsString
    val reminderMsg = event.getOption("message").getAsString
    DurationMs.parse(timeInput) match
      case None =>
        event
          .replyEmbeds(
            EmbedBuilder()
              .setColor(Color.RED)
              .setDescription("Invalid time format, use something like `10s`, `5m`, `2h`, or `1d`.")
              .build()
          )
          .queue()
      case Some(delay) if delay < 1000 || delay > 31L * 24 * 60 * 60 * 1000 =>
        event
          .replyEmbeds(
            EmbedBuilder()
              .setColor(Color.RED)
              .setDescription(
                "Invalid time format, use something like `10s`, `5m`, `2h`, or `1d`."
              )
              .build()
          )
          .queue()
      case Some(delay) if delay < 15000 || delay > 604800000L =>
        event
          .replyEmbeds(
            EmbedBuilder()
              .setColor(Color.RED)
              .setTitle("Time out of range")
              .setDescription(
                "I can only remind you for at least **15 seconds** and at most **7 days**. Why? Because this command is just for fun, and your device probably has a reminder app."
              )
              .build()
          )
          .queue()
      case Some(delay) =>
        val scheduledAt = Instant.now()
        val row = ActionRow.of(
          Button.success("remind_dm", "Message me"),
          Button.primary("remind_here", "Mention me in this channel")
        )
        val embed =
          EmbedBuilder().setColor(ExerinityCorpus.Accent).setDescription("Gotcha - where should I remind you?").build()
        event.replyEmbeds(embed).setComponents(row).queue { hook =>
          hook.retrieveOriginal().queue { message =>
            val jump =
              if event.isFromGuild then
                Some(
                  s"https://discord.com/channels/${event.getGuild.getId}/${event.getChannel.getId}/${message.getId}"
                )
              else None
            ComponentSessions.putRemind(
              message.getIdLong,
              ComponentSessions.RemindSession(
                event.getUser.getIdLong,
                event.getChannel.getIdLong,
                timeInput,
                reminderMsg,
                delay,
                scheduledAt.toEpochMilli,
                hook,
                jump
              ),
              120000L
            )
          }
        }

  def onButton(event: ButtonInteractionEvent, ctx: Corpus): Unit =
    val msgId = event.getMessageIdLong
    val session = ComponentSessions.getRemind(msgId)
    if session == null then
      event
        .replyEmbeds(EmbedBuilder().setColor(Color.RED).setDescription("Timed out :wave:").build())
        .setEphemeral(true)
        .queue()
      return
    if event.getUser.getIdLong != session.userId then
      event
        .replyEmbeds(EmbedBuilder().setColor(Color.RED).setDescription("This is not for you").build())
        .setEphemeral(true)
        .queue()
      return
    ComponentSessions.removeRemind(msgId)
    val here = event.getComponentId == "remind_here"
    event.deferEdit().queue(
      _ =>
        if here then
          session.hook
            .editOriginalEmbeds(
              EmbedBuilder()
                .setColor(ExerinityCorpus.Accent)
                .setDescription(
                  s"Noted, I will remind you **here** in **${session.timeInput}** about:\n> ${session.reminderMsg}"
                )
                .build()
            )
            .setComponents()
            .queue()
          scheduleReminder(ctx, session, here)
        else
          event.getUser.openPrivateChannel().queue(
            _ =>
              session.hook
                .editOriginalEmbeds(
                  EmbedBuilder()
                    .setColor(ExerinityCorpus.Accent)
                    .setDescription(
                      s"Noted, I will **DM you** in **${session.timeInput}** about:\n> ${session.reminderMsg}"
                    )
                    .build()
                )
                .setComponents()
                .queue()
              scheduleReminder(ctx, session, here = false),
            _ =>
              session.hook
                .editOriginalEmbeds(
                  EmbedBuilder().setColor(Color.RED).setDescription("I cannot DM you!").build()
                )
                .setComponents()
                .queue()
          )
      ,
      _.printStackTrace()
    )

  private def scheduleReminder(ctx: Corpus, session: ComponentSessions.RemindSession, here: Boolean): Unit =
    val task: Runnable = () =>
      try
        val embed = EmbedBuilder()
          .setTitle("Reminder")
          .setColor(ExerinityCorpus.Accent)
          .setDescription(
            session.reminderMsg +
              (if !here then session.jumpUrl.map(u => s"\n\nYou set it here: $u").getOrElse("") else "")
          )
          .setFooter(s"Originally scheduled at ${Instant.ofEpochMilli(session.scheduledAtMs).toString}")
          .build()
        val content = s"<@${session.userId}>"
        if here then
          val ch = ctx.jda.getTextChannelById(session.channelId)
          if ch != null then ch.sendMessageEmbeds(embed).setContent(content).queue()
        else
          ctx.jda.retrieveUserById(session.userId).queue(
            u => u.openPrivateChannel().queue(ch => ch.sendMessageEmbeds(embed).setContent(content).queue()),
            _ => ()
          )
      catch case _: Throwable => ()
    scheduler.schedule(task, session.delayMs, TimeUnit.MILLISECONDS)
