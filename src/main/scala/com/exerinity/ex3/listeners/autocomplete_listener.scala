package com.exerinity.ex3.listeners

import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.CommandCorpus
import net.dv8tion.jda.api.events.interaction.command.CommandAutoCompleteInteractionEvent
import net.dv8tion.jda.api.hooks.ListenerAdapter

final class AutocompleteListener(ctx: Corpus) extends ListenerAdapter:

  override def onCommandAutoCompleteInteraction(event: CommandAutoCompleteInteractionEvent): Unit =
    CommandCorpus.slashByName.get(event.getName).foreach { cmd =>
      try cmd.autocomplete(event, ctx)
      catch case e: Exception => e.printStackTrace()
    }
