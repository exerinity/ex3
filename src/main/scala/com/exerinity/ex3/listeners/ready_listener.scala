package com.exerinity.ex3.listeners

import com.exerinity.ex3.corpus.Corpus
import net.dv8tion.jda.api.events.session.ReadyEvent
import net.dv8tion.jda.api.hooks.ListenerAdapter

import scala.jdk.CollectionConverters.*

final class ReadyListener(
    ctx: Corpus,
    startedAt: Long
) extends ListenerAdapter:

  override def onReady(event: ReadyEvent): Unit =
    ctx.readyAtMs = Some(System.currentTimeMillis())
    val ms = System.currentTimeMillis() - startedAt
    println(s"Done loading, took $ms ms")
    println(s"Logged in as ${event.getJDA.getSelfUser.getName} - ${event.getJDA.getSelfUser.getId}")

    Option(event.getJDA.getTextChannelById(ctx.config.logChannelId)).foreach { ch =>
      ch.sendMessage(s"bot restarted - took $ms ms").queue()
    }

    event.getJDA.getGuilds.asScala.foreach { guild =>
      guild.loadMembers().onError(_.printStackTrace())
    }
