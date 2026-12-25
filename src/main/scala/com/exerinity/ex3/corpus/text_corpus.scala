package com.exerinity.ex3.corpus

object TextCorpus:

  def clip(text: String, max: Int): String =
    if text.length <= max then text else text.take(max - 3) + "..."
