package com.exerinity.ex3.services

import java.net.URLEncoder
import java.nio.charset.StandardCharsets

object UrlCodec:

  def encode(text: String): String = URLEncoder.encode(text, StandardCharsets.UTF_8)

  def encode_path(text: String): String = encode(text).replace("+", "%20")
