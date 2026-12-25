package com.exerinity.ex3.commands.tools

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.corpus.OptionCorpus.flag
import com.exerinity.ex3.corpus.ReplyCorpus.{defer, fail}
import com.exerinity.ex3.services.{HttpJson, Json, UrlCodec}
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}
import net.dv8tion.jda.api.utils.data.{DataArray, DataObject}

object DictionaryCommand extends SlashCommand:

  def name: String = "dictionary"

  def data =
    Commands
      .slash(name, "🟩 TOOLS: get a definition and more on a word")
      .addOptions(
        OptionData(OptionType.STRING, "word", "the word", true),
        OptionData(
          OptionType.BOOLEAN,
          "ephemeral",
          "to reply as \"only you can see this message\"",
          false
        )
      )

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    val query = event.getOption("word").getAsString
    val url = s"https://api.dictionaryapi.dev/api/v2/entries/en/${UrlCodec.encode(query)}"
    val notFound = s"Could not find the word **$query** :x:"

    defer(event, ctx, notFound, flag(event, "ephemeral")) {
      val response = HttpJson.get(url)
      response.statusCode() match
        case 200 =>
          val entries = DataArray.fromJson(response.body())
          if entries.isEmpty then fail(event, notFound)
          else
            val embed = buildEmbed(entries.getObject(0))
            event.getHook.editOriginalEmbeds(embed).queue()
        case code if code >= 500 => fail(event, "Dictionary API is unavailable right now")
        case _                   => fail(event, notFound)
    }

  private def buildEmbed(entry: DataObject) =
    val word = Json.opt_string(entry, "word").getOrElse("?")
    val phonetics = Json
      .objects(entry, "phonetics")
      .flatMap(Json.opt_string(_, "text"))
      .headOption
      .getOrElse("N/A")

    val allDefs = Json.objects(entry, "meanings").flatMap(Json.objects(_, "definitions"))

    val definition =
      allDefs.flatMap(Json.opt_string(_, "definition")).headOption.getOrElse("No definition available")

    val example = allDefs.flatMap(Json.opt_string(_, "example")).headOption

    val sourceUrl = Json.strings(entry, "sourceUrls").headOption.filter(_.nonEmpty)

    val builder = EmbedBuilder()
      .setColor(ExerinityCorpus.Accent)
      .setTitle(word)
      .setDescription(definition)

    if phonetics != "N/A" then builder.addField("Phonetics", phonetics, false)
    example.foreach(ex => builder.addField("Example", ex, false))
    sourceUrl.foreach(url => builder.addField("Source", url, false))

    builder.build()
