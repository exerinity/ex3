package com.exerinity.ex3.corpus

import com.exerinity.ex3.config.BotConfig
import com.exerinity.ex3.services.ExecCounter
import net.dv8tion.jda.api.JDA

final class Corpus(
    val jda: JDA,
    val config: BotConfig,
    val execCounter: ExecCounter,
    val processStartedAtMs: Long
):
  @volatile var sessionExecs: Long = 0L
  @volatile var readyAtMs: Option[Long] = None

  def botUptimeMs: Long =
    val from = readyAtMs.getOrElse(processStartedAtMs)
    System.currentTimeMillis() - from
