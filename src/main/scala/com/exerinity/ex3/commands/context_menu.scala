package com.exerinity.ex3.commands

import com.exerinity.ex3.corpus.Corpus
import net.dv8tion.jda.api.events.interaction.command.{
  MessageContextInteractionEvent,
  UserContextInteractionEvent
}
import net.dv8tion.jda.api.interactions.commands.build.CommandData

trait ContextMenuCommand:
  def name: String
  def data: CommandData

  def execute(
      event: MessageContextInteractionEvent | UserContextInteractionEvent,
      ctx: Corpus
  ): Unit
