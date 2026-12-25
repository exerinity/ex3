package com.exerinity.ex3.listeners

import com.exerinity.ex3.Main
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.InteractionCorpus
import com.exerinity.ex3.services.WebhookReporter
import net.dv8tion.jda.api.interactions.callbacks.IReplyCallback

object CommandDispatch:

  def recordSuccess(ctx: Corpus): Unit =
    ctx.sessionExecs.incrementAndGet()
    ctx.execCounter.recordExecution()

  def onCommandFailure(
      interaction: IReplyCallback,
      reporter: WebhookReporter,
      title: String,
      error: Throwable
  ): Unit =
    error.printStackTrace()
    reporter.report(title, Main.stackTraceOf(error))
    InteractionCorpus.replyErrorEmbed(interaction)
