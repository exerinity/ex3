package com.exerinity.ex3.commands.tools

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

object WeatherCommand extends SlashCommand:

  def name: String = "weather"

  def data =
    Commands
      .slash(name, "🟩 TOOLS: get the weather")
      .addOptions(
        OptionData(OptionType.STRING, "location", "the location", true),
        OptionData(OptionType.BOOLEAN, "ephemeral", "to reply as \"only you can see this message\"", false)
      )

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    ctx.config.weatherApiKey match
      case None =>
        event.replyEmbeds(red("Weather API key is not configured :x:")).queue()
      case Some(apiKey) =>
        val query = event.getOption("location").getAsString
        val eph = Option(event.getOption("ephemeral")).exists(_.getAsBoolean)
        val enc = URLEncoder.encode(query, StandardCharsets.UTF_8)
        event.deferReply(eph).queue(
          _ =>
            try lookup(event, query, enc, apiKey)
            catch case _: Throwable => event.getHook.editOriginalEmbeds(red("No results :no_entry:")).queue()
          ,
          _.printStackTrace()
        )

  private def lookup(event: SlashCommandInteractionEvent, query: String, enc: String, apiKey: String): Unit =
    val data =
      DataObject.fromJson(
        HttpJson
          .get(s"https://api.openweathermap.org/data/2.5/weather?q=$enc&appid=$apiKey&units=metric")
          .body()
      )
    if data.getInt("cod", 200) == 404 then
      event.getHook.editOriginalEmbeds(red("No results :no_entry:")).queue()
    else
      val weather = data.getArray("weather").getObject(0)
      val main = data.getObject("main")
      val wind = data.getObject("wind")
      val sys = data.getObject("sys")
      val tempC = main.getDouble("temp")
      val feelsC = main.getDouble("feels_like")
      val tempF = tempC * 9.0 / 5.0 + 32.0
      val feelsF = feelsC * 9.0 / 5.0 + 32.0
      val icon = weather.getString("icon", "")
      val country = sys.getString("country", "").toLowerCase
      val embed = EmbedBuilder()
        .setTitle(data.getString("name", query))
        .setThumbnail(if country.isEmpty then null else s"https://flagcdn.com/w320/$country.png")
        .setColor(ExerinityCorpus.Accent)
        .setAuthor("Weather", "https://openweathermap.org", s"https://openweathermap.org/img/wn/$icon.png")
        .setDescription(weather.getString("description", ""))
        .addField("Temperature", f"$tempC%.1f°C / $tempF%.1f°F", false)
        .addField("Feels like", f"$feelsC%.1f°C / $feelsF%.1f°F", false)
        .addField("Humidity", s"${main.getInt("humidity")}%", false)
        .addField("Wind speed", s"${wind.getDouble("speed")}m/s", false)
        .build()
      event.getHook.editOriginalEmbeds(embed).queue()

  private def red(text: String) = EmbedBuilder().setColor(Color.RED).setDescription(text).build()
