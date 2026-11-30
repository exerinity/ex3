package com.exerinity.ex3.commands.misc

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.build.Commands

import java.time.ZonedDateTime
import java.time.format.DateTimeFormatter

object ServerTimeCommand extends SlashCommand:

  def name: String = "server-time"

  def data = Commands.slash(name, "🟥 MISC: provides server time")

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    val formatted = ZonedDateTime.now.format(DateTimeFormatter.RFC_1123_DATE_TIME)
    event.reply(s"```$formatted```").queue()
