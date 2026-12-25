package com.exerinity.ex3.config;

import io.github.cdimascio.dotenv.Dotenv;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.List;
import java.util.Optional;
import java.util.Set;
import java.util.stream.Collectors;

public record BotConfig(
    String token,
    long applicationId,
    long logChannelId,
    Optional<String> errorWebhookUrl,
    Set<Long> ownerUserIds,
    Optional<String> abstractApiKey,
    Optional<String> steamKey,
    Optional<String> exchangeKey,
    Optional<String> blueskyIdentifier,
    Optional<String> blueskyPassword,
    Optional<String> spotifyClientId,
    Optional<String> spotifyClientSecret,
    Optional<String> googleApiKey,
    Optional<String> mistranslateGoogleApiKey,
    Optional<String> cloudflareApiKey,
    Optional<String> cloudflareAccountId,
    Optional<String> youtubeApiKey,
    Optional<String> newsApiKey,
    Optional<String> lastfmApiKey,
    Optional<String> ninjaApiKey,
    Optional<String> weatherApiKey,
    Optional<String> restCountriesApiKey,
    Optional<String> unsplashClientId,
    Path execCountFile) {

  public static BotConfig load() {
    return load(findDotenv());
  }

  public static BotConfig load(Dotenv dotenv) {
    var token =
        findToken(dotenv)
            .orElseThrow(
                () ->
                    new IllegalStateException(
                        "Set DISCORD_TOKEN or TOKEN in the environment or in a .env file (repo root or scala/)"));
    var owners = env(dotenv, "OWNER_IDS").orElse("683100147512770602,972907501127344179");
    var dataDir = Path.of(System.getenv().getOrDefault("EX3_DATA_DIR", "."));

    return new BotConfig(
        token,
        env(dotenv, "APPLICATION_ID").map(Long::parseLong).orElse(757780137449226272L),
        env(dotenv, "LOG_CHANNEL_ID").map(Long::parseLong).orElse(1399308455239614525L),
        env(dotenv, "ERROR_WEBHOOK_URL"),
        parseIds(owners),
        env(dotenv, "ABSTRACT"),
        env(dotenv, "STEAM"),
        env(dotenv, "EX"),
        env(dotenv, "BLUESKY"),
        env(dotenv, "BSPW"),
        env(dotenv, "SPOTIFYID"),
        env(dotenv, "SPOTIFYSECRET"),
        env(dotenv, "GOOGLE"),
        env(dotenv, "MISTRANSLATE"),
        env(dotenv, "CLOUD"),
        env(dotenv, "CLOUDID"),
        env(dotenv, "YOUTUBE"),
        env(dotenv, "NEWS"),
        env(dotenv, "LFM"),
        env(dotenv, "NINJA"),
        env(dotenv, "WEATHER"),
        env(dotenv, "REST_COUNTRIES"),
        env(dotenv, "UNSPLASH"),
        dataDir.resolve("commands.txt"));
  }

  private static Set<Long> parseIds(String ids) {
    return Arrays.stream(ids.split(","))
        .map(String::trim)
        .filter(id -> !id.isEmpty())
        .map(Long::parseLong)
        .collect(Collectors.toUnmodifiableSet());
  }

  private static Optional<String> env(Dotenv dotenv, String key) {
    return Optional.ofNullable(dotenv.get(key)).filter(value -> !value.isEmpty());
  }

  private static Optional<String> findToken(Dotenv dotenv) {
    return env(dotenv, "DISCORD_TOKEN").or(() -> env(dotenv, "TOKEN"));
  }

  private static Dotenv findDotenv() {
    for (var dir : List.of(".", "..", "../..")) {
      try {
        var dotenv = Dotenv.configure().directory(dir).filename(".env").ignoreIfMissing().load();
        if (findToken(dotenv).isPresent()) return dotenv;
      } catch (RuntimeException ignored) {
      }
    }
    return Dotenv.configure().ignoreIfMissing().load();
  }
}
