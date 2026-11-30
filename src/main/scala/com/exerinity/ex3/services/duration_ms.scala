package com.exerinity.ex3.services

object DurationMs:

  private val multipliers = Map(
    "ms" -> 1L,
    "s"  -> 1000L,
    "m"  -> 60L * 1000L,
    "h"  -> 60L * 60L * 1000L,
    "d"  -> 24L * 60L * 60L * 1000L,
    "w"  -> 7L * 24L * 60L * 60L * 1000L
  )

  def parse(input: String): Option[Long] =
    val trimmed = input.trim.toLowerCase
    val m = """^(\d+)(ms|s|m|h|d|w)$""".r.findFirstMatchIn(trimmed)
    m.flatMap { hit =>
      val value = hit.group(1).toLongOption.getOrElse(0L)
      multipliers.get(hit.group(2)).map(_ * value)
    }

  def describeLong(ms: Long): String =
    if ms >= 24L * 60 * 60 * 1000 then s"${ms / (24L * 60 * 60 * 1000)} days"
    else if ms >= 60L * 60 * 1000 then s"${ms / (60L * 60 * 1000)} hours"
    else if ms >= 60L * 1000 then s"${ms / (60L * 1000)} minutes"
    else s"${ms / 1000L} seconds"
