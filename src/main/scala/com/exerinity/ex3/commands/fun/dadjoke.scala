package com.exerinity.ex3.commands.`fun`

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.services.HttpJson
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData, SubcommandData}
import net.dv8tion.jda.api.utils.data.{DataArray, DataObject}

import java.awt.Color
import java.net.URLEncoder
import java.nio.charset.StandardCharsets

object DadjokeCommand extends SlashCommand:

  def name: String = "dadjoke"

  private val userAgent = "ex3-discord-bot - https://exerinity.com/"

  def data =
    Commands
      .slash(name, "🟨 FUN: get or search dad jokes")
      .addSubcommands(
        new SubcommandData("get", "🟨 FUN: get a random dad joke"),
        new SubcommandData("search", "🟨 FUN: search dad jokes").addOptions(
          OptionData(OptionType.STRING, "query", "search query", true)
        )
      )

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    event.deferReply().queue(
      _ =>
        try run(event)
        catch case _: Throwable => fail(event, "Could not fetch - try again later?")
      ,
      _.printStackTrace()
    )

  private def run(event: SlashCommandInteractionEvent): Unit =
    event.getSubcommandName match
      case "get" =>
        val response = HttpJson.get(
          "https://icanhazdadjoke.com/",
          headers = Map("Accept" -> "text/plain", "User-Agent" -> userAgent)
        )
        if response.statusCode() >= 300 then
          fail(event, "Could not fetch a joke right now")
        else
          val embed = EmbedBuilder().setColor(ExerinityCorpus.Accent).setDescription(response.body()).build()
          event.getHook.editOriginalEmbeds(embed).queue()
      case "search" =>
        val query = event.getOption("query").getAsString
        val encoded = URLEncoder.encode(query, StandardCharsets.UTF_8)
        val response = HttpJson.get(
          s"https://icanhazdadjoke.com/search?term=$encoded",
          headers = Map("Accept" -> "application/json", "User-Agent" -> userAgent)
        )
        if response.statusCode() >= 300 then
          fail(event, "Could not search jokes right now")
        else
          val data = DataObject.fromJson(response.body())
          val total = data.getInt("total_jokes", 0)
          if total == 0 then
            fail(event, "Nothing found")
          else
            val jokes = objectsIn(data.getArray("results")).flatMap(o => optString(o, "joke"))
            val text = jokes.mkString("\n\n").take(4096)
            val embed = EmbedBuilder().setColor(ExerinityCorpus.Accent).setDescription(text).build()
            event.getHook.editOriginalEmbeds(embed).queue()
      case _ => ()

  private def objectsIn(array: DataArray): Seq[DataObject] =
    (0 until array.length()).map(array.getObject)

  private def optString(obj: DataObject, key: String): Option[String] =
    if obj.isNull(key) then None
    else Option(obj.getString(key, null)).filter(_.nonEmpty)

  private def fail(event: SlashCommandInteractionEvent, text: String): Unit =
    val embed = EmbedBuilder().setColor(Color.RED).setDescription(text).build()
    event.getHook.editOriginalEmbeds(embed).queue()
