package com.exerinity.ex3.commands.`fun`

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ReplyCorpus.defer
import com.exerinity.ex3.services.HttpJson
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.build.Commands
import net.dv8tion.jda.api.utils.data.DataObject

object RandomScreenshotCommand extends SlashCommand:

  def name: String = "random-screenshot"

  def data = Commands.slash(name, "🟨 FUN: get a random screenshot")

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    defer(event, ctx, "Failed to get a screenshot :no_entry:") {
      val data =
        DataObject.fromJson(HttpJson.get("https://rainbowunicorn.cz/v1/screenshots/random").body())
      val url = data.getObject("payload").getString("screenUrl")
      event.getHook.editOriginal(url).queue()
    }
