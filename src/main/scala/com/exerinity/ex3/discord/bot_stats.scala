package com.exerinity.ex3.discord

import com.sun.management.OperatingSystemMXBean

import java.lang.management.ManagementFactory
import java.nio.file.{Files, Path}
import java.text.NumberFormat
import net.dv8tion.jda.api.JDA
import net.dv8tion.jda.api.utils.data.DataObject

import scala.jdk.CollectionConverters.*

object BotStats:

  private val nf = NumberFormat.getIntegerInstance

  def formatCount(n: Long): String = nf.format(n)

  def member_count(jda: JDA): Long = jda.getGuilds.asScala.map(_.getMemberCount.toLong).sum

  def uptimeDhmr(ms: Long): (Long, Long, Long, Long) =
    val s = ms / 1000
    (s / 86400, (s / 3600) % 24, (s / 60) % 60, s % 60)

  def uptimeSentence(ms: Long): String =
    val (d, h, m, s) = uptimeDhmr(ms)
    s"$d days $h hours $m minutes $s seconds"

  final case class HeapMb(used: Double, max: Double, committed: Double)

  def heapMb: HeapMb =
    val usage = ManagementFactory.getMemoryMXBean.getHeapMemoryUsage
    HeapMb(
      toMb(usage.getUsed),
      toMb(usage.getMax),
      toMb(usage.getCommitted)
    )

  def heapUsedMb: Double = heapMb.used

  private def toMb(bytes: Long): Double =
    Math.round(bytes / 1024.0 / 1024.0 * 100) / 100.0

  def cpuModel: String =
    try
      val lines = Files.readAllLines(Path.of("/proc/cpuinfo"))
      lines.asScala
        .find(_.startsWith("model name"))
        .orElse(lines.asScala.find(_.startsWith("Model")))
        .map(_.split(":", 2)(1).trim)
        .filter(_.nonEmpty)
        .getOrElse(cpuModelFallback)
    catch
      case _: Exception => cpuModelFallback

  private def cpuModelFallback: String =
    val arch = ManagementFactory.getOperatingSystemMXBean.getArch
    sys.props.getOrElse("os.name", arch)

  def processCpuUsagePercent: Option[Double] =
    ManagementFactory.getOperatingSystemMXBean match
      case bean: OperatingSystemMXBean =>
        val load = bean.getProcessCpuLoad
        if load < 0 then None else Some(Math.round(load * 10000.0) / 100.0)
      case _ => None

  def jvmRuntime: String = ManagementFactory.getRuntimeMXBean.getVmName

  def scalaVersion: String =
    val stream = getClass.getResourceAsStream("/ex3_scala.version")
    if stream == null then scala.util.Properties.versionNumberString
    else
      try new String(stream.readAllBytes(), java.nio.charset.StandardCharsets.UTF_8).trim
      finally stream.close()

  def loadAverages(): Seq[String] =
    try
      val line = Files.readString(Path.of("/proc/loadavg"))
      line.split("\\s+").take(3).map(v => f"${v.toDouble}%.2f").toSeq
    catch
      case _: Exception =>
        val one = ManagementFactory.getOperatingSystemMXBean.getSystemLoadAverage
        Seq(f"$one%.2f")

  def systemUptimeMs: Option[Long] =
    try
      val line = Files.readString(Path.of("/proc/uptime"))
      line.split("\\s+").headOption.map(seconds => (seconds.toDouble * 1000).toLong)
    catch
      case _: Exception => None

  def version: (String, String) =
    val stream = getClass.getResourceAsStream("/ex3_version.json")
    if stream == null then ("?", "?")
    else
      val text = new String(stream.readAllBytes(), java.nio.charset.StandardCharsets.UTF_8)
      val obj = DataObject.fromJson(text)
      (obj.getString("number", "?"), obj.getString("misc", "?"))
