package com.exerinity.ex3.discord;

import com.sun.management.OperatingSystemMXBean;
import java.io.IOException;
import java.io.UncheckedIOException;
import java.lang.management.ManagementFactory;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.text.NumberFormat;
import java.util.Arrays;
import java.util.List;
import java.util.OptionalDouble;
import java.util.OptionalLong;
import net.dv8tion.jda.api.JDA;
import net.dv8tion.jda.api.entities.Guild;
import net.dv8tion.jda.api.utils.data.DataObject;

public final class BotStats {

  public record HeapMb(double used, double max, double committed) {}

  public record Version(String number, String misc) {}

  private BotStats() {}

  public static String formatCount(long n) {
    return NumberFormat.getIntegerInstance().format(n);
  }

  public static long member_count(JDA jda) {
    return jda.getGuilds().stream().mapToLong(Guild::getMemberCount).sum();
  }

  public static String uptimeSentence(long ms) {
    var s = ms / 1000;
    return "%d days %d hours %d minutes %d seconds"
        .formatted(s / 86400, (s / 3600) % 24, (s / 60) % 60, s % 60);
  }

  public static HeapMb heapMb() {
    var usage = ManagementFactory.getMemoryMXBean().getHeapMemoryUsage();
    return new HeapMb(toMb(usage.getUsed()), toMb(usage.getMax()), toMb(usage.getCommitted()));
  }

  private static double toMb(long bytes) {
    return Math.round(bytes / 1024.0 / 1024.0 * 100) / 100.0;
  }

  public static String cpuModel() {
    try {
      var lines = Files.readAllLines(Path.of("/proc/cpuinfo"));
      return lines.stream()
          .filter(line -> line.startsWith("model name"))
          .findFirst()
          .or(() -> lines.stream().filter(line -> line.startsWith("Model")).findFirst())
          .map(line -> line.split(":", 2)[1].trim())
          .filter(model -> !model.isEmpty())
          .orElseGet(BotStats::cpuModelFallback);
    } catch (Exception e) {
      return cpuModelFallback();
    }
  }

  private static String cpuModelFallback() {
    return System.getProperty("os.name", ManagementFactory.getOperatingSystemMXBean().getArch());
  }

  public static OptionalDouble processCpuUsagePercent() {
    if (ManagementFactory.getOperatingSystemMXBean() instanceof OperatingSystemMXBean bean) {
      var load = bean.getProcessCpuLoad();
      if (load >= 0) return OptionalDouble.of(Math.round(load * 10000.0) / 100.0);
    }
    return OptionalDouble.empty();
  }

  public static String jvmRuntime() {
    return ManagementFactory.getRuntimeMXBean().getVmName();
  }

  public static String scalaVersion() {
    var text = resource("/ex3_scala.version");
    return text == null ? scala.util.Properties.versionNumberString() : text.trim();
  }

  public static List<String> loadAverages() {
    try {
      var line = Files.readString(Path.of("/proc/loadavg"));
      return Arrays.stream(line.split("\\s+"))
          .limit(3)
          .map(v -> "%.2f".formatted(Double.parseDouble(v)))
          .toList();
    } catch (Exception e) {
      return List.of("%.2f".formatted(ManagementFactory.getOperatingSystemMXBean().getSystemLoadAverage()));
    }
  }

  public static OptionalLong systemUptimeMs() {
    try {
      var line = Files.readString(Path.of("/proc/uptime"));
      return OptionalLong.of((long) (Double.parseDouble(line.split("\\s+")[0]) * 1000));
    } catch (Exception e) {
      return OptionalLong.empty();
    }
  }

  public static Version version() {
    var text = resource("/ex3_version.json");
    if (text == null) return new Version("?", "?");
    var obj = DataObject.fromJson(text);
    return new Version(obj.getString("number", "?"), obj.getString("misc", "?"));
  }

  private static String resource(String path) {
    try (var stream = BotStats.class.getResourceAsStream(path)) {
      return stream == null ? null : new String(stream.readAllBytes(), StandardCharsets.UTF_8);
    } catch (IOException e) {
      throw new UncheckedIOException(e);
    }
  }
}
