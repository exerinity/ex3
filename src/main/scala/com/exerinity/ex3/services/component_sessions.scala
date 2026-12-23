package com.exerinity.ex3.services

import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.component.GenericComponentInteractionCreateEvent
import net.dv8tion.jda.api.interactions.InteractionHook

import java.awt.Color

import java.util.concurrent.{ConcurrentHashMap, Executors, ScheduledFuture, TimeUnit}

object ComponentSessions:

  private val scheduler = Executors.newSingleThreadScheduledExecutor()
  private val timeouts = new ConcurrentHashMap[Long, (ScheduledFuture[?], () => Unit)]
  private val TimeoutMs = 90000L
  private val ExpiredText = s"This interaction has expired after ${TimeoutMs / 1000} seconds of inactivity"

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

  private val commands = new ConcurrentHashMap[Long, CommandsSession]()
  private val remind = new ConcurrentHashMap[Long, RemindSession]()
  private val youtube = new ConcurrentHashMap[Long, YoutubeSession]()
  private val news = new ConcurrentHashMap[Long, NewsSession]()
  private val thumbnail = new ConcurrentHashMap[Long, ThumbnailSession]()
  private val unsplash = new ConcurrentHashMap[Long, UnsplashSession]()
  private val steamGame = new ConcurrentHashMap[Long, SteamGameSession]()
  private val robloxGame = new ConcurrentHashMap[Long, RobloxGameSession]()

  def claim[S >: Null <: Session](event: GenericComponentInteractionCreateEvent, session: S): S =
    if session == null then
      reject(event, ExpiredText)
      null
    else if event.getUser.getIdLong != session.userId then
      reject(event, "This is not for you")
      null
    else
      Option(timeouts.get(event.getMessageIdLong)).foreach { (_, action) =>
        scheduleTimeout(event.getMessageIdLong)(action())
      }
      session

  private def reject(event: GenericComponentInteractionCreateEvent, text: String): Unit =
    event.replyEmbeds(EmbedBuilder().setColor(Color.RED).setDescription(text).build()).setEphemeral(true).queue()

  def putCommands(messageId: Long, session: CommandsSession): Unit =
    commands.put(messageId, session)
    scheduleTimeout(messageId) {
      commands.remove(messageId)
    }

  def getCommands(messageId: Long): CommandsSession = commands.get(messageId)

  def putRemind(messageId: Long, session: RemindSession): Unit =
    remind.put(messageId, session)
    scheduleTimeout(messageId) {
      remind.remove(messageId) match
        case null => ()
        case s =>
          s.hook
            .editOriginalEmbeds(
              net.dv8tion.jda.api.EmbedBuilder()
                .setColor(java.awt.Color.RED)
                .setDescription(ExpiredText)
                .build()
            )
            .setComponents()
            .queue()
    }

  def getRemind(messageId: Long): RemindSession = remind.get(messageId)

  def removeRemind(messageId: Long): RemindSession =
    cancelTimeout(messageId)
    remind.remove(messageId)

  def putYoutube(messageId: Long, session: YoutubeSession): Unit =
    youtube.put(messageId, session)
    scheduleTimeout(messageId) {
      youtube.remove(messageId)
    }

  def getYoutube(messageId: Long): YoutubeSession = youtube.get(messageId)

  def removeYoutube(messageId: Long): Unit =
    cancelTimeout(messageId)
    youtube.remove(messageId)

  def putNews(messageId: Long, session: NewsSession): Unit =
    news.put(messageId, session)
    scheduleTimeout(messageId) {
      news.remove(messageId)
    }

  def getNews(messageId: Long): NewsSession = news.get(messageId)

  def removeNews(messageId: Long): Unit =
    cancelTimeout(messageId)
    news.remove(messageId)

  def putThumbnail(messageId: Long, session: ThumbnailSession): Unit =
    thumbnail.put(messageId, session)
    scheduleTimeout(messageId) {
      thumbnail.remove(messageId)
    }

  def getThumbnail(messageId: Long): ThumbnailSession = thumbnail.get(messageId)

  def removeThumbnail(messageId: Long): Unit =
    cancelTimeout(messageId)
    thumbnail.remove(messageId)

  def putUnsplash(messageId: Long, session: UnsplashSession): Unit =
    unsplash.put(messageId, session)
    scheduleTimeout(messageId) {
      unsplash.remove(messageId)
      ()
    }

  def getUnsplash(messageId: Long): UnsplashSession = unsplash.get(messageId)

  def removeUnsplash(messageId: Long): Unit =
    cancelTimeout(messageId)
    unsplash.remove(messageId)

  def putSteamGame(messageId: Long, session: SteamGameSession): Unit =
    steamGame.put(messageId, session)
    scheduleTimeout(messageId) {
      steamGame.remove(messageId)
    }

  def getSteamGame(messageId: Long): SteamGameSession = steamGame.get(messageId)

  def removeSteamGame(messageId: Long): Unit =
    cancelTimeout(messageId)
    steamGame.remove(messageId)

  def putRobloxGame(messageId: Long, session: RobloxGameSession): Unit =
    robloxGame.put(messageId, session)
    scheduleTimeout(messageId) {
      robloxGame.remove(messageId)
    }

  def getRobloxGame(messageId: Long): RobloxGameSession = robloxGame.get(messageId)

  def removeRobloxGame(messageId: Long): Unit =
    cancelTimeout(messageId)
    robloxGame.remove(messageId)

  private def scheduleTimeout(messageId: Long)(action: => Unit): Unit =
    cancelTimeout(messageId)
    val task: Runnable = () =>
      timeouts.remove(messageId)
      try action catch case _: Throwable => ()
    val future = scheduler.schedule(task, TimeoutMs, TimeUnit.MILLISECONDS)
    timeouts.put(messageId, (future, () => action))

  private def cancelTimeout(messageId: Long): Unit =
    Option(timeouts.remove(messageId)).foreach((future, _) => future.cancel(false))
