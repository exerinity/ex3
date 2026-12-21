package com.exerinity.ex3.services

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.util.concurrent.{Executors, TimeUnit}
import java.util.concurrent.atomic.AtomicLong

final class ExecCounter(file: Path):

  private val memory = AtomicLong(load())
  private val written = AtomicLong(memory.get())

  Executors
    .newSingleThreadScheduledExecutor(Thread.ofVirtual().factory())
    .scheduleWithFixedDelay(() => flush(), 30, 30, TimeUnit.SECONDS)
  Runtime.getRuntime.addShutdownHook(Thread(() => flush()))

  private def flush(): Unit = synchronized {
    val current = memory.get()
    if current != written.get() then
      try
        Files.writeString(file, current.toString, StandardCharsets.UTF_8)
        written.set(current)
      catch case e: Throwable => e.printStackTrace()
  }

  private def load(): Long =
    if !Files.exists(file) then
      Files.writeString(file, "0", StandardCharsets.UTF_8)
      0L
    else
      val raw = Files.readString(file, StandardCharsets.UTF_8).trim
      raw.toLongOption.getOrElse(0L)

  def recordExecution(): Unit =
    memory.incrementAndGet()

  def total: Long = memory.get()
