package com.exerinity.ex3.corpus

import com.exerinity.ex3.Main
import com.exerinity.ex3.corpus.EmbedCorpus.red
import net.dv8tion.jda.api.interactions.callbacks.{IDeferrableCallback, IMessageEditCallback, IReplyCallback}
import net.dv8tion.jda.api.interactions.commands.CommandInteractionPayload
import net.dv8tion.jda.api.interactions.components.ComponentInteraction

object ReplyCorpus:

  val DefaultFailure: String = "Something went wrong :thinking:"
  val NoResults: String = "No results :no_entry:"

  def defer(
      event: IReplyCallback,
      ctx: Corpus,
      failure: String = DefaultFailure,
      ephemeral: Boolean = false
  )(body: => Unit): Unit =
    event.deferReply(ephemeral).queue(
      _ => guarded(event, ctx, failure)(body),
      _.printStackTrace()
    )

  def defer_edit(
      event: IMessageEditCallback,
      ctx: Corpus,
      failure: String = DefaultFailure
  )(body: => Unit): Unit =
    event.deferEdit().queue(
      _ => guarded(event, ctx, failure)(body),
      _.printStackTrace()
    )

  def fail(event: IDeferrableCallback, text: String): Unit =
    event.getHook.editOriginalEmbeds(red(text)).setComponents().queue()

  def no_results(event: IDeferrableCallback): Unit = fail(event, NoResults)

  def deny(event: IReplyCallback, text: String, ephemeral: Boolean = false): Unit =
    event.replyEmbeds(red(text)).setEphemeral(ephemeral).queue()

  private def guarded(event: IDeferrableCallback, ctx: Corpus, failure: String)(body: => Unit): Unit =
    try body
    catch
      case error: Throwable =>
        error.printStackTrace()
        fail(event, failure)
        ctx.reporter.report(
          s"Error in ${source(event)} by ${event.getUser.getName} (${event.getUser.getId}) in ${InteractionCorpus.guildLabel(event)}",
          Main.stackTraceOf(error)
        )

  private def source(event: IDeferrableCallback): String =
    event match
      case command: CommandInteractionPayload => s"/${command.getFullCommandName}"
      case component: ComponentInteraction    => s"component ${component.getComponentId}"
      case _                                  => "interaction"
