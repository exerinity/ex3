package com.exerinity.ex3.commands.`fun`

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.corpus.GuardCorpus.with_key
import com.exerinity.ex3.corpus.OptionCorpus.{flag, number}
import com.exerinity.ex3.corpus.ReplyCorpus.defer
import com.exerinity.ex3.services.{HttpJson, UrlCodec}
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}
import net.dv8tion.jda.api.utils.data.DataObject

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
    with_key(event, ctx.config.mistranslateGoogleApiKey, "Mistranslate API key") { googleKey =>
      defer(event, ctx, "Translation failed :no_entry:", flag(event, "ephemeral"))(mistranslate(event, googleKey))
    }

  private def mistranslate(event: SlashCommandInteractionEvent, googleKey: String): Unit =
    val loops = number(event, "times", 7)
    val start = System.currentTimeMillis()
    val chain = Random.shuffle(targets).take(loops)
    var tex = event.getOption("text").getAsString
    val timeline = scala.collection.mutable.ArrayBuffer[(String, String)]()
    var i = 0
    while i < chain.length do
      val from = if i == 0 then "en" else chain(i - 1)
      val to = chain(i)
      tex = googleTranslate(tex, from, to, googleKey)
      timeline += (s"Step ${i + 1}: $from ➜ $to" -> (if tex.nonEmpty then tex else "[Empty]"))
      i += 1
    val result = googleTranslate(tex, chain.last, "en", googleKey)
    val elapsed = System.currentTimeMillis() - start
    if flag(event, "concise", default = true) then event.getHook.editOriginal(result).queue()
    else
      val embed = EmbedBuilder()
        .setColor(ExerinityCorpus.Accent)
        .setDescription(s"```$result```")
      timeline.foreach { case (n, v) => embed.addField(n, v, false) }
      embed.setFooter(
        s"times: $loops\npath: ${(Seq("en") ++ chain ++ Seq("en")).mkString(" ➜ ")}\ntook $elapsed ms"
      )
      event.getHook.editOriginalEmbeds(embed.build()).queue()

  private def googleTranslate(text: String, source: String, target: String, googleKey: String): String =
    val params = Map(
      "params.client"             -> "gtx",
      "dataTypes"                 -> "TRANSLATION",
      "key"                       -> googleKey,
      "query.sourceLanguage"      -> source,
      "query.targetLanguage"      -> target,
      "query.text"                -> text
    )
    val qs = params.map { case (k, v) => s"${UrlCodec.encode(k)}=${UrlCodec.encode(v)}" }.mkString("&")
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
