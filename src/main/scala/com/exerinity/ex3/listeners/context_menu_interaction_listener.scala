package com.exerinity.ex3.listeners

import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.InteractionCorpus
import com.exerinity.ex3.corpus.CommandCorpus
import com.exerinity.ex3.services.WebhookReporter
import net.dv8tion.jda.api.events.interaction.command.{
  MessageContextInteractionEvent,
  UserContextInteractionEvent
}
import net.dv8tion.jda.api.hooks.ListenerAdapter

final class ContextMenuInteractionListener(
    ctx: Corpus,
    reporter: WebhookReporter
) extends ListenerAdapter:

  override def onMessageContextInteraction(event: MessageContextInteractionEvent): Unit =
    dispatch(event.getName, event)

  override def onUserContextInteraction(event: UserContextInteractionEvent): Unit =
    dispatch(event.getName, event)

  private def dispatch(
      name: String,
      event: MessageContextInteractionEvent | UserContextInteractionEvent
  ): Unit =
    CommandCorpus.contextByName.get(name) match
      case None =>
        System.err.println(s"${event.getUser.getName} triggered unknown context menu \"$name\"")
        InteractionCorpus.replyEphemeral(event, InteractionCorpus.NotFoundMessage)
      case Some(cmd) =>
        try
          cmd.execute(event, ctx)
          CommandDispatch.recordSuccess(ctx)
        catch
          case error: Throwable =>
            val label =
              event match
                case e: MessageContextInteractionEvent => InteractionCorpus.guildLabel(e)
                case e: UserContextInteractionEvent    => InteractionCorpus.guildLabel(e)
            CommandDispatch.onCommandFailure(
              event,
              reporter,
              s"Error executing context menu \"$name\" by ${event.getUser.getName} (${event.getUser.getId}) in $label",
              error
            )
