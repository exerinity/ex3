package com.exerinity.ex3.services

import com.exerinity.ex3.config.BotConfig
import net.dv8tion.jda.api.utils.data.DataObject

import java.net.URI
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.nio.charset.StandardCharsets

final class WebhookReporter(config: BotConfig):

  private val client = HttpClient.newHttpClient()

  def report(title: String, body: String): Unit =
    config.errorWebhookUrl.ifPresent { url =>
      val header = title.take(200)
      val clipped = body.take(2000 - header.length - 12)
      val payload = DataObject.empty().put("content", s"$header\n```\n$clipped\n```").toString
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
