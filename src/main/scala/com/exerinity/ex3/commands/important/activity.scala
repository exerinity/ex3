package com.exerinity.ex3.commands.important

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.OwnerCorpus
import net.dv8tion.jda.api.OnlineStatus
import net.dv8tion.jda.api.entities.Activity
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}

object ActivityCommand extends SlashCommand:

  def name: String = "activity"

  def data =
    Commands
      .slash(name, "⛔ OWNER: set the activity")
      .addOptions(
        OptionData(OptionType.STRING, "type", "type", true)
          .addChoice("Playing", "PLAYING")
          .addChoice("Listening", "LISTENING")
          .addChoice("Watching", "WATCHING")
          .addChoice("Streaming", "STREAMING")
          .addChoice("Competing", "COMPETING")
          .addChoice("Custom", "CUSTOM"),
        OptionData(OptionType.STRING, "text", "text", true),
        OptionData(OptionType.STRING, "status", "status")
          .addChoice("Online", "online")
          .addChoice("Idle", "idle")
          .addChoice("Do Not Disturb", "dnd")
          .addChoice("Invisible", "invisible")
      )

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    if !OwnerCorpus.isOwner(ctx, event.getUser.getIdLong) then
      event.reply("no").setEphemeral(true).queue()
      return
    try
      val kind = event.getOption("type").getAsString
      val text = event.getOption("text").getAsString
      val statusRaw = Option(event.getOption("status")).map(_.getAsString).getOrElse("online")
      val activity = kind match
        case "PLAYING"   => Activity.playing(text)
        case "STREAMING" => Activity.streaming(text, "https://twitch.tv/s")
        case "LISTENING" => Activity.listening(text)
        case "WATCHING"  => Activity.watching(text)
        case "COMPETING" => Activity.competing(text)
        case "CUSTOM"    => Activity.customStatus(text)
        case _           => Activity.playing(text)
      val status = statusRaw match
        case "idle"       => OnlineStatus.IDLE
        case "dnd"        => OnlineStatus.DO_NOT_DISTURB
        case "invisible"  => OnlineStatus.INVISIBLE
        case _            => OnlineStatus.ONLINE
      ctx.jda.getPresence.setActivity(activity)
      ctx.jda.getPresence.setStatus(status)
      event.reply("ok").setEphemeral(true).queue()
    catch
      case _: Throwable => event.reply("err").setEphemeral(true).queue()
