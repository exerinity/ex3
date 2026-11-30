package com.exerinity.ex3.services

import com.exerinity.ex3.Main

object JvmHooks:

  def install(reporter: WebhookReporter): Unit =
    val previous = Thread.getDefaultUncaughtExceptionHandler
    Thread.setDefaultUncaughtExceptionHandler { (thread, error) =>
      System.err.println(s"Uncaught on ${thread.getName}: $error")
      reporter.report(s"Uncaught on ${thread.getName}", Main.stackTraceOf(error))
      Option(previous).foreach(_.uncaughtException(thread, error))
    }
