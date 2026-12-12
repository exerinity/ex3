package com.exerinity.ex3.config

import io.github.cdimascio.dotenv.Dotenv

import scala.util.Try

final case class BotConfig(
    token: String,
    applicationId: Long,
    logChannelId: Long,
    errorWebhookUrl: Option[String],
    ownerUserIds: Set[Long],
    abstractApiKey: Option[String],
    steamKey: Option[String],
    exchangeKey: Option[String],
    blueskyIdentifier: Option[String],
    blueskyPassword: Option[String],
    spotifyClientId: Option[String],
    spotifyClientSecret: Option[String],
    googleApiKey: Option[String],
    mistranslateGoogleApiKey: Option[String],
    cloudflareApiKey: Option[String],
    cloudflareAccountId: Option[String],
    youtubeApiKey: Option[String],
    newsApiKey: Option[String],
    lastfmApiKey: Option[String],
    ninjaApiKey: Option[String],
    weatherApiKey: Option[String],
    restCountriesApiKey: Option[String],
    unsplashClientId: Option[String],
    execCountFile: java.nio.file.Path
)

object BotConfig:

  def load(): BotConfig = load(findDotenv())

  def load(dotenv: Dotenv): BotConfig =
    val token = envOr(dotenv, "DISCORD_TOKEN")
      .orElse(envOr(dotenv, "TOKEN"))
      .getOrElse:
        throw new IllegalStateException(
          "Set DISCORD_TOKEN or TOKEN in the environment or in a .env file (repo root or scala/)"
        )

    val applicationId = envOr(dotenv, "APPLICATION_ID", Some("757780137449226272"))
      .map(_.toLong)
      .getOrElse(757780137449226272L)

    val logChannelId = envOr(dotenv, "LOG_CHANNEL_ID", Some("1399308455239614525"))
      .map(_.toLong)
      .getOrElse(1399308455239614525L)

    val errorWebhook = envOr(dotenv, "ERROR_WEBHOOK_URL")

    val owners = envOr(
      dotenv,
      "OWNER_IDS",
      Some("683100147512770602,972907501127344179")
    )
      .map(_.split(",").map(_.trim).filter(_.nonEmpty).map(_.toLong).toSet)
      .getOrElse(Set.empty)

    val abstractKey = envOr(dotenv, "ABSTRACT")
    val steamKey = envOr(dotenv, "STEAM")
    val exchangeKey = envOr(dotenv, "EX")
    val blueskyIdentifier = envOr(dotenv, "BLUESKY")
    val blueskyPassword = envOr(dotenv, "BSPW")
    val spotifyClientId = envOr(dotenv, "SPOTIFYID")
    val spotifyClientSecret = envOr(dotenv, "SPOTIFYSECRET")
    val googleApiKey = envOr(dotenv, "GOOGLE")
    val mistranslateGoogleApiKey = envOr(dotenv, "MISTRANSLATE")
    val cloudflareApiKey = envOr(dotenv, "CLOUD")
    val cloudflareAccountId = envOr(dotenv, "CLOUDID")
    val youtubeApiKey = envOr(dotenv, "YOUTUBE")
    val newsApiKey = envOr(dotenv, "NEWS")
    val lastfmApiKey = envOr(dotenv, "LFM")
    val ninjaApiKey = envOr(dotenv, "NINJA")
    val weatherApiKey = envOr(dotenv, "WEATHER")
    val restCountriesApiKey = envOr(dotenv, "REST_COUNTRIES")
    val unsplashClientId = envOr(dotenv, "UNSPLASH")

    val dataDir = java.nio.file.Path.of(sys.env.getOrElse("EX3_DATA_DIR", "."))
    val execFile = dataDir.resolve("commands.txt")

    BotConfig(
      token = token,
      applicationId = applicationId,
      logChannelId = logChannelId,
      errorWebhookUrl = errorWebhook,
      ownerUserIds = owners,
      abstractApiKey = abstractKey,
      steamKey = steamKey,
      exchangeKey = exchangeKey,
      blueskyIdentifier = blueskyIdentifier,
      blueskyPassword = blueskyPassword,
      spotifyClientId = spotifyClientId,
      spotifyClientSecret = spotifyClientSecret,
      googleApiKey = googleApiKey,
      mistranslateGoogleApiKey = mistranslateGoogleApiKey,
      cloudflareApiKey = cloudflareApiKey,
      cloudflareAccountId = cloudflareAccountId,
      youtubeApiKey = youtubeApiKey,
      newsApiKey = newsApiKey,
      lastfmApiKey = lastfmApiKey,
      ninjaApiKey = ninjaApiKey,
      weatherApiKey = weatherApiKey,
      restCountriesApiKey = restCountriesApiKey,
      unsplashClientId = unsplashClientId,
      execCountFile = execFile
    )

  private def envOr(dotenv: Dotenv, key: String, default: Option[String] = None): Option[String] =
    Option(dotenv.get(key)).filter(_.nonEmpty).orElse(default)

  private def findDotenv(): Dotenv =
    val dirs = Seq(".", "..", "../..")
    dirs.view
      .flatMap { dir =>
        Try(
          Dotenv.configure().directory(dir).filename(".env").ignoreIfMissing().load()
        ).toOption
      }
      .find { d =>
        envOr(d, "DISCORD_TOKEN").nonEmpty || envOr(d, "TOKEN").nonEmpty
      }
      .getOrElse(Dotenv.configure().ignoreIfMissing().load())
