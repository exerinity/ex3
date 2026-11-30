package com.exerinity.ex3.services

import net.dv8tion.jda.api.interactions.InteractionHook

import java.util.concurrent.{ConcurrentHashMap, Executors, ScheduledFuture, TimeUnit}

object ComponentSessions:

  private val scheduler = Executors.newSingleThreadScheduledExecutor()
  private val timeouts = new ConcurrentHashMap[Long, ScheduledFuture[?]]

  final case class RemindSession(
      userId: Long,
      channelId: Long,
      timeInput: String,
      reminderMsg: String,
      delayMs: Long,
      scheduledAtMs: Long,
      hook: InteractionHook,
      jumpUrl: Option[String]
  )

  final case class YoutubeSession(
      userId: Long,
      apiKey: String,
      videoIds: Seq[String]
  )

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
  )

  final case class ThumbnailItem(videoId: String, title: String, channelTitle: String)

  final case class ThumbnailSession(
      userId: Long,
      items: Seq[ThumbnailItem]
  )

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
  )

  final case class SteamGameSession(userId: Long)

  final case class RobloxGameSession(userId: Long)

  private val remind = new ConcurrentHashMap[Long, RemindSession]()
  private val youtube = new ConcurrentHashMap[Long, YoutubeSession]()
  private val news = new ConcurrentHashMap[Long, NewsSession]()
  private val thumbnail = new ConcurrentHashMap[Long, ThumbnailSession]()
  private val unsplash = new ConcurrentHashMap[Long, UnsplashSession]()
  private val steamGame = new ConcurrentHashMap[Long, SteamGameSession]()
  private val robloxGame = new ConcurrentHashMap[Long, RobloxGameSession]()

  def putRemind(messageId: Long, session: RemindSession, timeoutMs: Long): Unit =
    remind.put(messageId, session)
    scheduleTimeout(messageId, timeoutMs) {
      remind.remove(messageId) match
        case null => ()
        case s =>
          s.hook
            .editOriginalEmbeds(
              net.dv8tion.jda.api.EmbedBuilder()
                .setColor(java.awt.Color.RED)
                .setDescription("Timed out :wave:")
                .build()
            )
            .setComponents()
            .queue()
    }

  def getRemind(messageId: Long): RemindSession = remind.get(messageId)

  def removeRemind(messageId: Long): RemindSession =
    cancelTimeout(messageId)
    remind.remove(messageId)

  def putYoutube(messageId: Long, session: YoutubeSession, timeoutMs: Long): Unit =
    youtube.put(messageId, session)
    scheduleTimeout(messageId, timeoutMs) {
      youtube.remove(messageId)
    }

  def getYoutube(messageId: Long): YoutubeSession = youtube.get(messageId)

  def removeYoutube(messageId: Long): Unit =
    cancelTimeout(messageId)
    youtube.remove(messageId)

  def putNews(messageId: Long, session: NewsSession, timeoutMs: Long): Unit =
    news.put(messageId, session)
    scheduleTimeout(messageId, timeoutMs) {
      news.remove(messageId)
    }

  def getNews(messageId: Long): NewsSession = news.get(messageId)

  def removeNews(messageId: Long): Unit =
    cancelTimeout(messageId)
    news.remove(messageId)

  def putThumbnail(messageId: Long, session: ThumbnailSession, timeoutMs: Long): Unit =
    thumbnail.put(messageId, session)
    scheduleTimeout(messageId, timeoutMs) {
      thumbnail.remove(messageId)
    }

  def getThumbnail(messageId: Long): ThumbnailSession = thumbnail.get(messageId)

  def removeThumbnail(messageId: Long): Unit =
    cancelTimeout(messageId)
    thumbnail.remove(messageId)

  def putUnsplash(messageId: Long, session: UnsplashSession, timeoutMs: Long): Unit =
    unsplash.put(messageId, session)
    scheduleTimeout(messageId, timeoutMs) {
      unsplash.remove(messageId)
      ()
    }

  def getUnsplash(messageId: Long): UnsplashSession = unsplash.get(messageId)

  def removeUnsplash(messageId: Long): Unit =
    cancelTimeout(messageId)
    unsplash.remove(messageId)

  def putSteamGame(messageId: Long, session: SteamGameSession, timeoutMs: Long): Unit =
    steamGame.put(messageId, session)
    scheduleTimeout(messageId, timeoutMs) {
      steamGame.remove(messageId)
    }

  def getSteamGame(messageId: Long): SteamGameSession = steamGame.get(messageId)

  def removeSteamGame(messageId: Long): Unit =
    cancelTimeout(messageId)
    steamGame.remove(messageId)

  def putRobloxGame(messageId: Long, session: RobloxGameSession, timeoutMs: Long): Unit =
    robloxGame.put(messageId, session)
    scheduleTimeout(messageId, timeoutMs) {
      robloxGame.remove(messageId)
    }

  def getRobloxGame(messageId: Long): RobloxGameSession = robloxGame.get(messageId)

  def removeRobloxGame(messageId: Long): Unit =
    cancelTimeout(messageId)
    robloxGame.remove(messageId)

  private def scheduleTimeout(messageId: Long, ms: Long)(action: => Unit): Unit =
    cancelTimeout(messageId)
    val task: Runnable = () =>
      try action catch case _: Throwable => ()
    val future = scheduler.schedule(task, ms, TimeUnit.MILLISECONDS)
    timeouts.put(messageId, future)

  private def cancelTimeout(messageId: Long): Unit =
    Option(timeouts.remove(messageId)).foreach(_.cancel(false))
