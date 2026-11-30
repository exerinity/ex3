package com.exerinity.ex3.listeners

import com.exerinity.ex3.corpus.Corpus
import net.dv8tion.jda.api.JDA
import net.dv8tion.jda.api.events.guild.GuildJoinEvent
import net.dv8tion.jda.api.events.guild.GuildLeaveEvent
import net.dv8tion.jda.api.hooks.ListenerAdapter

final class GuildListener(ctx: Corpus) extends ListenerAdapter:

  override def onGuildJoin(event: GuildJoinEvent): Unit =
    notify(event.getJDA, s"added to a new guild - now in ${event.getJDA.getGuilds.size()} guilds")

  override def onGuildLeave(event: GuildLeaveEvent): Unit =
    notify(event.getJDA, s"removed from a guild - now in ${event.getJDA.getGuilds.size()} guilds")

  private def notify(jda: JDA, text: String): Unit =
    Option(jda.getTextChannelById(ctx.config.logChannelId)).foreach(
      _.sendMessage(text).queue()
    )
