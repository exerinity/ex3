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
import scala.collection.mutable

object PopulationCommand extends SlashCommand:

  def name: String = "population"

  @volatile private var countryNameToCode: Map[String, String] = Map.empty
  @volatile private var codesLoaded = false

  def data =
    Commands
      .slash(name, "🟩 TOOLS: get population for a country and calculate other relating miscellaneous aspects")
      .addOptions(OptionData(OptionType.STRING, "country", "the country to query", true))

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    ctx.config.ninjaApiKey match
      case None =>
        event.replyEmbeds(red("API Ninjas key is not configured :x:")).queue()
      case Some(apiKey) =>
        event.deferReply().queue(
          _ =>
            loadCountryCodes()
            val country = event.getOption("country").getAsString
            val enc = URLEncoder.encode(country, StandardCharsets.UTF_8)
            try
              val resp = HttpJson.get(
                s"https://api.api-ninjas.com/v1/population?country=$enc",
                headers = Map("X-Api-Key" -> apiKey)
              )
              val data = DataObject.fromJson(resp.body())
              val historical = data.getArray("historical_population")
              val forecast = data.getArray("population_forecast")
              if historical == null || forecast == null || data.getString("country_name", "").isEmpty then
                event.getHook.editOriginalEmbeds(red("No results :no_entry:")).queue()
              else
                buildEmbed(data, historical, forecast).foreach { embed =>
                  event.getHook.editOriginalEmbeds(embed).queue()
                }
            catch case _: Throwable => event.getHook.editOriginalEmbeds(red("No results :no_entry:")).queue()
          ,
          _.printStackTrace()
        )

  private def buildEmbed(
      data: DataObject,
      historical: DataArray,
      forecast: DataArray
  ): Option[net.dv8tion.jda.api.entities.MessageEmbed] =
    val countryName = data.getString("country_name")
    val latest = historical.getObject(0)
    var previous: DataObject = null
    var i = 0
    while i < historical.length() do
      val y = historical.getObject(i)
      if y.getInt("year", 0) == 2023 then previous = y
      i += 1
    val histLen = historical.length()
    var sumGrowth = 0.0
    var sumFertility = 0.0
    i = 0
    while i < histLen do
      val y = historical.getObject(i)
      sumGrowth += y.getDouble("yearly_change_percentage", 0.0)
      sumFertility += y.getDouble("fertility_rate", 0.0)
      i += 1
    val avgGrowth = sumGrowth / histLen
    val avgFertility = sumFertility / histLen
    val popChange =
      if previous != null then latest.getLong("population", 0L) - previous.getLong("population", 0L) else 0L
    val rankChange = if previous != null then previous.getInt("rank", 0) - latest.getInt("rank", 0) else 0
    val popChangeText =
      if popChange == 0 then "unchanged"
      else
        s"${if popChange > 0 then "increased" else "decreased"} by ${Math.abs(popChange)}"
    val rankChangeText =
      if rankChange == 0 then "unchanged"
      else
        s"${if rankChange > 0 then "moved up" else "dropped"} ${Math.abs(rankChange)} place${if Math.abs(rankChange) > 1 then "s" else ""}"
    val forecast2050 = forecast.getObject(forecast.length() - 1)
    val embed = EmbedBuilder()
      .setTitle(s"$countryName: ${formatPop(latest.getLong("population", 0L))}")
      .setColor(ExerinityCorpus.Accent)
    embed.addField("Change since 2023", popChangeText, true)
    embed.addField(
      "Yearly change",
      s"${latest.getLong("yearly_change", 0L)} (${latest.getDouble("yearly_change_percentage", 0.0)}%)",
      true
    )
    embed.addField("Median age", latest.getDouble("median_age", 0.0).toString, true)
    embed.addField("Fertility rate", latest.getDouble("fertility_rate", 0.0).toString, true)
    embed.addField(
      "Urban population",
      s"${formatPop(latest.getLong("urban_population", 0L))} (${latest.getDouble("urban_population_pct", 0.0)}%)",
      true
    )
    embed.addField("Global rank (2024)", s"#${latest.getInt("rank", 0)} - $rankChangeText", true)
    embed.addField("Average growth rate (1955-2024)", f"$avgGrowth%.2f%%", true)
    embed.addField("Average fertility rate (1955-2024)", f"$avgFertility%.2f", true)
    embed.addField(
      "2050 forecast",
      s"${formatPop(forecast2050.getLong("population", 0L))} people, ${forecast2050.getDouble("yearly_change_percentage", 0.0)}% growth",
      false
    )
    countryNameToCode.get(countryName.toLowerCase).foreach { code =>
      embed.setThumbnail(s"https://flagcdn.com/w320/$code.png")
    }
    Some(embed.build())

  private def formatPop(n: Long): String = f"$n%,d"

  private def loadCountryCodes(): Unit =
    if codesLoaded then return
    PopulationCommand.synchronized {
      if !codesLoaded then
        try
          val json = DataObject.fromJson(HttpJson.get("https://flagcdn.com/en/codes.json").body())
          val map = mutable.HashMap.empty[String, String]
          import scala.jdk.CollectionConverters._
          json.keys().asScala.foreach { code =>
            map.update(json.getString(code).toLowerCase, code)
          }
          countryNameToCode = map.toMap
          codesLoaded = true
        catch case _: Throwable => ()
    }

  private def red(text: String) = EmbedBuilder().setColor(Color.RED).setDescription(text).build()
