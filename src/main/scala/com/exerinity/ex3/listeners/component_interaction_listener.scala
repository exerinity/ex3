package com.exerinity.ex3.listeners

import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.services.ComponentHandler
import net.dv8tion.jda.api.events.interaction.component.{
  ButtonInteractionEvent,
  StringSelectInteractionEvent
}
import net.dv8tion.jda.api.hooks.ListenerAdapter

final class ComponentInteractionListener(ctx: Corpus) extends ListenerAdapter:

  override def onButtonInteraction(event: ButtonInteractionEvent): Unit =
    ComponentHandler.handleButton(event, ctx)

  override def onStringSelectInteraction(event: StringSelectInteractionEvent): Unit =
    ComponentHandler.handleSelect(event, ctx)