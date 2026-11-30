package com.exerinity.ex3

import com.exerinity.ex3.config.BotConfig
import com.exerinity.ex3.runtime.BotRuntime
import com.exerinity.ex3.services.{JvmHooks, WebhookReporter}

import java.io.{PrintWriter, StringWriter}

object Main:

  def main(args: Array[String]): Unit =
    println("Loading...")
    val startedAt = System.currentTimeMillis()
    val config = BotConfig.load()
    val reporter = WebhookReporter(config)
    JvmHooks.install(reporter)

    BotRuntime.start(config, startedAt, reporter).awaitShutdown()

  def stackTraceOf(error: Throwable): String =
    val sw = StringWriter()
    error.printStackTrace(PrintWriter(sw))
    sw.toString
