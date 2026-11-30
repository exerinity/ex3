package com.exerinity.ex3.services

import com.exerinity.ex3.config.BotConfig

import java.net.URI
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.nio.charset.StandardCharsets

final class WebhookReporter(config: BotConfig):

  private val client = HttpClient.newHttpClient()

  def report(title: String, body: String): Unit =
    config.errorWebhookUrl.foreach { url =>
      val payload =
        s"""{"content":${jsonString(s"$title\n```\n$body\n```")}}"""
      try
        val request = HttpRequest
          .newBuilder(URI.create(url))
          .header("Content-Type", "application/json")
          .POST(HttpRequest.BodyPublishers.ofString(payload, StandardCharsets.UTF_8))
          .build()
        client.send(request, HttpResponse.BodyHandlers.discarding())
      catch
        case e: Exception => e.printStackTrace()
    }

  private def jsonString(s: String): String =
    "\"" + s
        .replace("\\", "\\\\")
        .replace("\"", "\\\"")
        .replace("\n", "\\n")
        .replace("\r", "\\r")
      + "\""
