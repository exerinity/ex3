package com.exerinity.ex3.commands.important

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.build.Commands

object PrivacyCommand extends SlashCommand:

  def name: String = "privacy"

  def data = Commands.slash(name, "⬛ IMPORTANT: privacy policy")

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    event.reply("<https://bot.exerinity.com/i/privacy>").setEphemeral(true).queue()
