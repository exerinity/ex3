package com.exerinity.ex3.commands

import com.exerinity.ex3.corpus.Corpus
import net.dv8tion.jda.api.events.interaction.command.{
  CommandAutoCompleteInteractionEvent,
  SlashCommandInteractionEvent
}
import net.dv8tion.jda.api.interactions.commands.build.SlashCommandData

trait SlashCommand:
  def name: String
  def data: SlashCommandData
  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit

  def autocomplete(event: CommandAutoCompleteInteractionEvent, ctx: Corpus): Unit = ()
