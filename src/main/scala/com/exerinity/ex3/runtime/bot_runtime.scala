package com.exerinity.ex3.runtime

import com.exerinity.ex3.config.BotConfig
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.listeners.{
  AutocompleteListener,
  ComponentInteractionListener,
  ContextMenuInteractionListener,
  GuildListener,
  InteractionListener,
  JdaDiagnosticListener,
  ReadyListener
}
import com.exerinity.ex3.services.{ExecCounter, WebhookReporter}
import net.dv8tion.jda.api.JDA
import net.dv8tion.jda.api.requests.GatewayIntent

import java.util.concurrent.Executors

object BotRuntime:

  def start(config: BotConfig, startedAtMs: Long, reporter: WebhookReporter): JDA =
    val execCounter = ExecCounter(config.execCountFile)
    val jda = net.dv8tion.jda.api.JDABuilder
      .createDefault(config.token)
      .enableIntents(GatewayIntent.GUILD_MEMBERS)
      .setEventPool(Executors.newVirtualThreadPerTaskExecutor(), true)
      .setCallbackPool(Executors.newVirtualThreadPerTaskExecutor(), true)
      .build()

    val ctx = Corpus(jda, config, execCounter, startedAtMs, reporter)
    jda.addEventListener(
      ReadyListener(ctx, startedAtMs),
      GuildListener(ctx),
      InteractionListener(ctx, reporter),
      ContextMenuInteractionListener(ctx, reporter),
      AutocompleteListener(ctx),
      ComponentInteractionListener(ctx),
      JdaDiagnosticListener(reporter)
    )
    jda
