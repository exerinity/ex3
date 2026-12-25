package com.exerinity.ex3.commands.moderation

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.corpus.GuardCorpus.require_guild
import com.exerinity.ex3.corpus.ModerationCorpus.has_permission
import com.exerinity.ex3.corpus.ReplyCorpus.{defer, deny, fail}
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.Permission
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}

object SlowmodeCommand extends SlashCommand:

  def name: String = "slowmode"

  def data =
    Commands
      .slash(name, "🟧 MODERATION: set the slowmode of a channel")
      .addOptions(
        OptionData(OptionType.INTEGER, "seconds", "set the slowmode duration in seconds (0 to disable)")
      )

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    if !require_guild(event) then return
    val channel = event.getChannel match
      case tc: net.dv8tion.jda.api.entities.channel.concrete.TextChannel => tc
      case _ =>
        deny(event, "This command can only be used in a text channel :no_entry:")
        return
    val secondsOpt = Option(event.getOption("seconds")).map(_.getAsInt)
    secondsOpt match
      case None =>
        val current = channel.getSlowmode()
        if current == 0 then deny(event, "There is no slowmode, set one by providing a time to this command :x: ")
        else
          event
            .replyEmbeds(
              EmbedBuilder().setColor(ExerinityCorpus.Accent).setDescription(formatDuration(current)).build()
            )
            .queue()
      case Some(seconds) =>
        defer(event, ctx) {
          if has_permission(event, Permission.MANAGE_CHANNEL, "manage channels") then
            if seconds < 0 || seconds > 21600 then fail(event, "Must be between 0 and 21600 seconds :no_entry:")
            else
              channel.getManager.setSlowmode(seconds).queue(
                _ =>
                  val desc =
                    if seconds == 0 then "Slowmode is now disabled"
                    else s"Slowmode is now set to ${formatDuration(seconds)}"
                  event.getHook
                    .editOriginalEmbeds(EmbedBuilder().setColor(ExerinityCorpus.Accent).setDescription(desc).build())
                    .queue()
                ,
                _ => fail(event, "Failed to set slowmode :no_entry:")
              )
        }

  private def formatDuration(seconds: Int): String =
    if seconds < 60 then s"$seconds second${if seconds == 1 then "" else "s"}"
    else if seconds < 3600 then
      val minutes = seconds / 60
      s"$minutes minute${if minutes == 1 then "" else "s"}"
    else
      val hours = seconds / 3600.0
      val hres = f"$hours%.2f"
      s"$hres hour${if hres == "1.00" then "" else "s"}"
