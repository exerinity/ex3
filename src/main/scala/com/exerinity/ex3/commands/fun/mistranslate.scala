package com.exerinity.ex3.commands.`fun`

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.services.HttpJson
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}
import net.dv8tion.jda.api.utils.data.DataObject

import java.awt.Color
import java.net.URLEncoder
import java.nio.charset.StandardCharsets
import scala.util.Random

object MistranslateCommand extends SlashCommand:

  def name: String = "mistranslate"

  private val targets = Seq(
    "lo", "uz", "yi", "km", "mt", "sm", "jw", "ht", "mg", "ceb", "am", "so", "xh", "gl", "pa", "mn", "su", "ps", "ny", "bo"
  )

  def data =
    Commands
      .slash(name, "🟨 FUN: translate text multiple times to see the end result")
      .addOptions(
        OptionData(OptionType.STRING, "text", "text to translate", true),
        OptionData(OptionType.INTEGER, "times", "how many times to translate (2-7, higher = less accuracy)")
          .setMinValue(2)
          .setMaxValue(7),
        OptionData(OptionType.BOOLEAN, "ephemeral", "only you can see the result"),
        OptionData(OptionType.BOOLEAN, "concise", "only return the final result and not the steps")
      )

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    ctx.config.mistranslateGoogleApiKey match
      case None =>
        event.replyEmbeds(red("Mistranslate API key is not configured :x:")).queue()
      case Some(googleKey) =>
        val text = event.getOption("text").getAsString
        val loops = Option(event.getOption("times")).map(_.getAsInt).getOrElse(7)
        val ephemeral = Option(event.getOption("ephemeral")).exists(_.getAsBoolean)
        val concise = Option(event.getOption("concise")).map(_.getAsBoolean).getOrElse(true)
        event.deferReply(ephemeral).queue(
          _ =>
            val start = System.currentTimeMillis()
            val chain = Random.shuffle(targets).take(loops)
            var tex = text
            val timeline = scala.collection.mutable.ArrayBuffer[(String, String)]()
            try
              var i = 0
              while i < chain.length do
                val from = if i == 0 then "en" else chain(i - 1)
                val to = chain(i)
                tex = googleTranslate(tex, from, to, googleKey)
                timeline += (s"Step ${i + 1}: $from ➜ $to" -> (if tex.nonEmpty then tex else "[Empty]"))
                i += 1
              val result = googleTranslate(tex, chain.last, "en", googleKey)
              val elapsed = System.currentTimeMillis() - start
              if concise then event.getHook.editOriginal(result).queue()
              else
                val embed = EmbedBuilder()
                  .setColor(ExerinityCorpus.Accent)
                  .setDescription(s"```$result```")
                timeline.foreach { case (n, v) => embed.addField(n, v, false) }
                embed.setFooter(
                  s"times: $loops\npath: ${(Seq("en") ++ chain ++ Seq("en")).mkString(" ➜ ")}\ntook $elapsed ms"
                )
                event.getHook.editOriginalEmbeds(embed.build()).queue()
            catch
              case _: Throwable =>
                event.getHook.editOriginalEmbeds(red("Translation failed :no_entry:")).queue()
          ,
          _.printStackTrace()
        )

  private def googleTranslate(text: String, source: String, target: String, googleKey: String): String =
    val params = Map(
      "params.client"             -> "gtx",
      "dataTypes"                 -> "TRANSLATION",
      "key"                       -> googleKey,
      "query.sourceLanguage"      -> source,
      "query.targetLanguage"      -> target,
      "query.text"                -> text
    )
    val qs = params.map { case (k, v) => s"${URLEncoder.encode(k, StandardCharsets.UTF_8)}=${URLEncoder.encode(v, StandardCharsets.UTF_8)}" }.mkString("&")
    val resp = HttpJson.get(s"https://translate-pa.googleapis.com/v1/translate?$qs")
    if resp.statusCode() >= 300 then throw new RuntimeException("translate")
    val data = DataObject.fromJson(resp.body())
    val t = data.getString("translation", null)
    if t != null then t
    else if data.isNull("data") then throw new RuntimeException("translate")
    else
      data
        .getObject("data")
        .getArray("translations")
        .getObject(0)
        .getString("translatedText", "")

  private def red(text: String) = EmbedBuilder().setColor(Color.RED).setDescription(text).build()
