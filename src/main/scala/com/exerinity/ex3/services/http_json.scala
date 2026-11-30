package com.exerinity.ex3.services

import java.net.URI
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.nio.charset.StandardCharsets
import java.time.Duration

object HttpJson:

  private val client: HttpClient =
    HttpClient
      .newBuilder()
      .connectTimeout(Duration.ofSeconds(20))
      .followRedirects(HttpClient.Redirect.NORMAL)
      .build()

  def get(
      url: String,
      timeoutSeconds: Long = 30,
      headers: Map[String, String] = Map.empty
  ): HttpResponse[String] =
    val builder = HttpRequest.newBuilder(URI.create(url)).timeout(Duration.ofSeconds(timeoutSeconds))
    headers.foreach { case (k, v) => builder.header(k, v) }
    client.send(builder.GET().build(), HttpResponse.BodyHandlers.ofString(StandardCharsets.UTF_8))

  def postJson(url: String, jsonBody: String): HttpResponse[Void] =
    val request = HttpRequest
      .newBuilder(URI.create(url))
      .timeout(Duration.ofSeconds(30))
      .header("Content-Type", "application/json")
      .POST(HttpRequest.BodyPublishers.ofString(jsonBody, StandardCharsets.UTF_8))
      .build()
    client.send(request, HttpResponse.BodyHandlers.discarding())

  def putJson(
      url: String,
      authorizationHeader: String,
      jsonBody: String
  ): HttpResponse[String] =
    val request = HttpRequest
      .newBuilder(URI.create(url))
      .timeout(Duration.ofSeconds(60))
      .header("Content-Type", "application/json")
      .header("Authorization", authorizationHeader)
      .PUT(HttpRequest.BodyPublishers.ofString(jsonBody, StandardCharsets.UTF_8))
      .build()
    client.send(request, HttpResponse.BodyHandlers.ofString(StandardCharsets.UTF_8))

  def postJsonWithResponse(
      url: String,
      jsonBody: String,
      headers: Map[String, String] = Map.empty,
      timeoutSeconds: Long = 60
  ): HttpResponse[String] =
    val builder = HttpRequest
      .newBuilder(URI.create(url))
      .timeout(Duration.ofSeconds(timeoutSeconds))
      .header("Content-Type", "application/json")
    headers.foreach { case (k, v) => builder.header(k, v) }
    val request =
      builder.POST(HttpRequest.BodyPublishers.ofString(jsonBody, StandardCharsets.UTF_8)).build()
    client.send(request, HttpResponse.BodyHandlers.ofString(StandardCharsets.UTF_8))

  def postForm(
      url: String,
      body: String,
      headers: Map[String, String] = Map.empty,
      timeoutSeconds: Long = 30
  ): HttpResponse[String] =
    val builder = HttpRequest
      .newBuilder(URI.create(url))
      .timeout(Duration.ofSeconds(timeoutSeconds))
      .header("Content-Type", "application/x-www-form-urlencoded")
    headers.foreach { case (k, v) => builder.header(k, v) }
    val request = builder.POST(HttpRequest.BodyPublishers.ofString(body, StandardCharsets.UTF_8)).build()
    client.send(request, HttpResponse.BodyHandlers.ofString(StandardCharsets.UTF_8))

  def getBytes(url: String, timeoutSeconds: Long = 120): HttpResponse[Array[Byte]] =
    val request = HttpRequest
      .newBuilder(URI.create(url))
      .timeout(Duration.ofSeconds(timeoutSeconds))
      .GET()
      .build()
    client.send(request, HttpResponse.BodyHandlers.ofByteArray())

  def postBytes(
      url: String,
      body: Array[Byte],
      headers: Map[String, String] = Map.empty,
      timeoutSeconds: Long = 120
  ): HttpResponse[String] =
    val builder = HttpRequest
      .newBuilder(URI.create(url))
      .timeout(Duration.ofSeconds(timeoutSeconds))
      .header("Content-Type", "application/octet-stream")
    headers.foreach { case (k, v) => builder.header(k, v) }
    val request = builder.POST(HttpRequest.BodyPublishers.ofByteArray(body)).build()
    client.send(request, HttpResponse.BodyHandlers.ofString(StandardCharsets.UTF_8))

  def postMultipart(
      url: String,
      boundary: String,
      body: Array[Byte],
      headers: Map[String, String] = Map.empty,
      timeoutSeconds: Long = 120
  ): HttpResponse[String] =
    val builder = HttpRequest
      .newBuilder(URI.create(url))
      .timeout(Duration.ofSeconds(timeoutSeconds))
      .header("Content-Type", s"multipart/form-data; boundary=$boundary")
    headers.foreach { case (k, v) => builder.header(k, v) }
    val request = builder.POST(HttpRequest.BodyPublishers.ofByteArray(body)).build()
    client.send(request, HttpResponse.BodyHandlers.ofString(StandardCharsets.UTF_8))
