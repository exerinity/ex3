package com.exerinity.ex3.commands.tools

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.services.HttpJson
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}
import net.dv8tion.jda.api.utils.data.{DataArray, DataObject}

import java.awt.Color
import java.net.URLEncoder
import java.nio.charset.StandardCharsets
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
    val ephemeral = Option(event.getOption("ephemeral")).exists(_.getAsBoolean)
    val encoded = URLEncoder.encode(query, StandardCharsets.UTF_8)
    val url = s"https://api.dictionaryapi.dev/api/v2/entries/en/$encoded"

    event.deferReply(ephemeral).queue(
      _ =>
        try
          val response = HttpJson.get(url)
          response.statusCode() match
            case 200 =>
              val entries = DataArray.fromJson(response.body())
              if entries.isEmpty then failReply(event, query, notFound = true)
              else
                val embed = buildEmbed(entries.getObject(0))
                event.getHook.editOriginalEmbeds(embed).queue()
            case 404 => failReply(event, query, notFound = true)
            case code if code >= 500 => failReply(event, query, notFound = false)
            case _                   => failReply(event, query, notFound = true)
        catch
          case _: Throwable => failReply(event, query, notFound = true)
      ,
      _.printStackTrace()
    )

  private def failReply(
      event: SlashCommandInteractionEvent,
      query: String,
      notFound: Boolean
  ): Unit =
    val text =
      if notFound then s"Could not find the word **$query** :x:"
      else "Dictionary API is unavailable right now"
    val embed = EmbedBuilder().setColor(Color.RED).setDescription(text).build()
    event.getHook.editOriginalEmbeds(embed).queue()

  private def optString(obj: DataObject, key: String): Option[String] =
    if obj.isNull(key) then None
    else Option(obj.getString(key, null)).filter(_.nonEmpty)

  private def objectsIn(array: DataArray): Seq[DataObject] =
    (0 until array.length()).map(array.getObject)

  private def buildEmbed(entry: DataObject) =
    val word = optString(entry, "word").getOrElse("?")
    val phonetics = objectsIn(entry.getArray("phonetics"))
      .flatMap(o => optString(o, "text"))
      .headOption
      .getOrElse("N/A")

    val meanings = objectsIn(entry.getArray("meanings"))
    val allDefs = meanings.flatMap(m => objectsIn(m.getArray("definitions")))

    val definition =
      allDefs.flatMap(d => optString(d, "definition")).headOption.getOrElse("No definition available")

    val example = allDefs.flatMap(d => optString(d, "example")).headOption

    val urls = entry.getArray("sourceUrls")
    val sourceUrl =
      if urls.isEmpty then None
      else Option(urls.getString(0)).filter(_.nonEmpty)

    val builder = EmbedBuilder()
      .setColor(ExerinityCorpus.Accent)
      .setTitle(word)
      .setDescription(definition)

    if phonetics != "N/A" then builder.addField("Phonetics", phonetics, false)
    example.foreach(ex => builder.addField("Example", ex, false))
    sourceUrl.foreach(url => builder.addField("Source", url, false))

    builder.build()
