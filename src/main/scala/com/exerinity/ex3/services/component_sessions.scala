package com.exerinity.ex3.services

import com.exerinity.ex3.corpus.EmbedCorpus.red
import net.dv8tion.jda.api.interactions.InteractionHook

object ComponentSessions:

  private val ExpiredText =
    s"This interaction has expired after ${SessionStore.TimeoutMs / 1000} seconds of inactivity"

  sealed trait Session:
    def userId: Long

  final case class CommandsSession(userId: Long) extends Session

  final case class RemindSession(
      userId: Long,
      channelId: Long,
      timeInput: String,
      reminderMsg: String,
      delayMs: Long,
      scheduledAtMs: Long,
      hook: InteractionHook,
      jumpUrl: Option[String]
  ) extends Session

  final case class YoutubeSession(
      userId: Long,
      apiKey: String,
      videoIds: Seq[String]
  ) extends Session

  final case class NewsArticle(
      sourceName: String,
      title: String,
      content: String,
      url: String,
      imageUrl: Option[String]
  )

  final case class NewsSession(
      userId: Long,
      articles: Seq[NewsArticle],
      var current: Int
  ) extends Session

  final case class ThumbnailItem(videoId: String, title: String, channelTitle: String)

  final case class ThumbnailSession(
      userId: Long,
      items: Seq[ThumbnailItem]
  ) extends Session

  final case class UnsplashImage(
      title: String,
      imageUrl: String,
      authorName: String,
      authorIcon: String,
      authorUrl: String
  )

  final case class UnsplashSession(
      userId: Long,
      images: Seq[UnsplashImage],
      var current: Int
  ) extends Session

  final case class SteamGameSession(userId: Long) extends Session

  final case class RobloxGameSession(userId: Long) extends Session

  val commands = SessionStore[CommandsSession]()
  val remind = SessionStore[RemindSession](expire_remind)
  val youtube = SessionStore[YoutubeSession]()
  val news = SessionStore[NewsSession]()
  val thumbnail = SessionStore[ThumbnailSession]()
  val unsplash = SessionStore[UnsplashSession]()
  val steam_game = SessionStore[SteamGameSession]()
  val roblox_game = SessionStore[RobloxGameSession]()

  private def expire_remind(session: RemindSession): Unit =
    session.hook.editOriginalEmbeds(red(ExpiredText)).setComponents().queue()
