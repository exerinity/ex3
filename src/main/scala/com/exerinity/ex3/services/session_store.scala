package com.exerinity.ex3.services

import com.exerinity.ex3.corpus.ReplyCorpus.deny
import net.dv8tion.jda.api.events.interaction.component.GenericComponentInteractionCreateEvent

import java.util.concurrent.{ConcurrentHashMap, Executors, ScheduledFuture, TimeUnit}

object SessionStore:

  val TimeoutMs = 90000L

  private val scheduler = Executors.newSingleThreadScheduledExecutor()

final class SessionStore[S >: Null <: ComponentSessions.Session](on_expire: S => Unit = (_: S) => ()):

  private val sessions = new ConcurrentHashMap[Long, S]()
  private val timeouts = new ConcurrentHashMap[Long, ScheduledFuture[?]]()

  def put(message_id: Long, session: S): Unit =
    sessions.put(message_id, session)
    schedule_timeout(message_id)

  def remove(message_id: Long): Unit =
    Option(timeouts.remove(message_id)).foreach(_.cancel(false))
    sessions.remove(message_id)

  def claim(event: GenericComponentInteractionCreateEvent): S =
    val session = sessions.get(event.getMessageIdLong)
    if session == null || event.getUser.getIdLong != session.userId then
      deny(event, "This interaction either has expired or is not yours", ephemeral = true)
      null
    else
      schedule_timeout(event.getMessageIdLong)
      session

  private def schedule_timeout(message_id: Long): Unit =
    val task: Runnable = () =>
      timeouts.remove(message_id)
      try Option(sessions.remove(message_id)).foreach(on_expire)
      catch case _: Throwable => ()
    val future = SessionStore.scheduler.schedule(task, SessionStore.TimeoutMs, TimeUnit.MILLISECONDS)
    Option(timeouts.put(message_id, future)).foreach(_.cancel(false))
