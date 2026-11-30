package com.exerinity.ex3.services

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.util.concurrent.atomic.AtomicLong

final class ExecCounter(file: Path):

  private val memory = AtomicLong(load())

  private def load(): Long =
    if !Files.exists(file) then
      Files.writeString(file, "0", StandardCharsets.UTF_8)
      0L
    else
      val raw = Files.readString(file, StandardCharsets.UTF_8).trim
      raw.toLongOption.getOrElse(0L)

  def recordExecution(): Unit =
    val next = memory.incrementAndGet()
    Files.writeString(file, next.toString, StandardCharsets.UTF_8)

  def total: Long = memory.get()
