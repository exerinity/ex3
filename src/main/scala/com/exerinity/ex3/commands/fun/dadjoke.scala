package com.exerinity.ex3.commands.`fun`

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.{ExerinityCorpus, LinkCorpus}
import com.exerinity.ex3.corpus.ReplyCorpus.{defer, fail}
import com.exerinity.ex3.services.{HttpJson, Json, UrlCodec}
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData, SubcommandData}
import net.dv8tion.jda.api.utils.data.DataObject

object DadjokeCommand extends SlashCommand:

  def name: String = "dadjoke"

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
    defer(event, ctx, "Could not fetch - try again later?")(run(event))

  private def run(event: SlashCommandInteractionEvent): Unit =
    event.getSubcommandName match
      case "get" =>
        val response = HttpJson.get(
          "https://icanhazdadjoke.com/",
          headers = Map("Accept" -> "text/plain", "User-Agent" -> LinkCorpus.UserAgent)
        )
        if response.statusCode() >= 300 then
          fail(event, "Could not fetch a joke right now")
        else
          val embed = EmbedBuilder().setColor(ExerinityCorpus.Accent).setDescription(response.body()).build()
          event.getHook.editOriginalEmbeds(embed).queue()
      case "search" =>
        val query = event.getOption("query").getAsString
        val encoded = UrlCodec.encode(query)
        val response = HttpJson.get(
          s"https://icanhazdadjoke.com/search?term=$encoded",
          headers = Map("Accept" -> "application/json", "User-Agent" -> LinkCorpus.UserAgent)
        )
        if response.statusCode() >= 300 then
          fail(event, "Could not search jokes right now")
        else
          val data = DataObject.fromJson(response.body())
          val total = data.getInt("total_jokes", 0)
          if total == 0 then
            fail(event, "Nothing found")
          else
            val jokes = Json.objects(data.getArray("results")).flatMap(Json.opt_string(_, "joke"))
            val text = jokes.mkString("\n\n").take(4096)
            val embed = EmbedBuilder().setColor(ExerinityCorpus.Accent).setDescription(text).build()
            event.getHook.editOriginalEmbeds(embed).queue()
      case _ => ()
