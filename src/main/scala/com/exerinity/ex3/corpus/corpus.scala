package com.exerinity.ex3.corpus

import com.exerinity.ex3.config.BotConfig
import com.exerinity.ex3.services.{ExecCounter, WebhookReporter}
import net.dv8tion.jda.api.JDA

import java.util.concurrent.atomic.AtomicLong

final class Corpus(
    val jda: JDA,
    val config: BotConfig,
    val execCounter: ExecCounter,
    val processStartedAtMs: Long,
    val reporter: WebhookReporter
):
  val sessionExecs = AtomicLong()
  @volatile var readyAtMs: Option[Long] = None

  def botUptimeMs: Long =
    val from = readyAtMs.getOrElse(processStartedAtMs)
    System.currentTimeMillis() - from
