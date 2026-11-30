package com.exerinity.ex3.listeners

import com.exerinity.ex3.Main
import com.exerinity.ex3.services.WebhookReporter
import net.dv8tion.jda.api.events.ExceptionEvent
import net.dv8tion.jda.api.events.session.SessionDisconnectEvent
import net.dv8tion.jda.api.hooks.ListenerAdapter
import org.slf4j.LoggerFactory

final class JdaDiagnosticListener(reporter: WebhookReporter) extends ListenerAdapter:

  private val log = LoggerFactory.getLogger(getClass)

  override def onException(event: ExceptionEvent): Unit =
    val error = event.getCause
    log.error("JDA internal exception", error)
    reporter.report("JDA internal exception", Main.stackTraceOf(error))

  override def onSessionDisconnect(event: SessionDisconnectEvent): Unit =
    log.warn("Gateway disconnect (code={}): {}", event.getCloseCode, event.getClientCloseFrame)
