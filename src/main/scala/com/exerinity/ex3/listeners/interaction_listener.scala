package com.exerinity.ex3.listeners

import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.InteractionCorpus
import com.exerinity.ex3.corpus.CommandCorpus
import com.exerinity.ex3.services.WebhookReporter
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.hooks.ListenerAdapter

final class InteractionListener(
    ctx: Corpus,
    reporter: WebhookReporter
) extends ListenerAdapter:

  override def onSlashCommandInteraction(event: SlashCommandInteractionEvent): Unit =
    CommandCorpus.slashByName.get(event.getName) match
      case None =>
        System.err.println(
          s"${event.getUser.getName} triggered unknown slash command \"${event.getName}\""
        )
        InteractionCorpus.replyEphemeral(event, InteractionCorpus.NotFoundMessage)
      case Some(cmd) =>
        try
          cmd.execute(event, ctx)
          CommandDispatch.recordSuccess(ctx)
        catch
          case error: Throwable =>
            CommandDispatch.onCommandFailure(
              event,
              reporter,
              s"Error executing /${event.getName} by ${event.getUser.getName} (${event.getUser.getId}) in ${InteractionCorpus.guildLabel(event)}",
              error
            )
