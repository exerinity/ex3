package com.exerinity.ex3.commands.important

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.OwnerCorpus
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.build.Commands

object StopCommand extends SlashCommand:

  def name: String = "stop"

  def data = Commands.slash(name, "⛔ OWNER: stop the bot")

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    if !OwnerCorpus.isOwner(ctx, event.getUser.getIdLong) then
      event.reply("no").setEphemeral(true).queue()
    else
      event
        .reply("ex3 is stopping... :wave:")
        .setEphemeral(true)
        .queue(
          _ =>
            ctx.jda.shutdown()
            System.exit(0)
          ,
          _.printStackTrace()
        )
