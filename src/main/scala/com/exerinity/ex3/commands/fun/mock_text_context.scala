package com.exerinity.ex3.commands.`fun`

import com.exerinity.ex3.commands.ContextMenuCommand
import com.exerinity.ex3.corpus.Corpus
import net.dv8tion.jda.api.events.interaction.command.{
  MessageContextInteractionEvent,
  UserContextInteractionEvent
}
import net.dv8tion.jda.api.interactions.commands.build.Commands

object MockTextContextCommand extends ContextMenuCommand:

  def name: String = "Mock Text"

  def data = Commands.message("Mock Text")

  def execute(
      event: MessageContextInteractionEvent | UserContextInteractionEvent,
      ctx: Corpus
  ): Unit =
    event match
      case e: MessageContextInteractionEvent =>
        val text = Option(e.getTarget.getContentRaw).getOrElse("")
        MockCommand.replyWithText(e, text)
      case _ => ()
