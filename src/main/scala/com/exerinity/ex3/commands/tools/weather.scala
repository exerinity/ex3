package com.exerinity.ex3.commands.tools

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.corpus.GuardCorpus.with_key
import com.exerinity.ex3.corpus.OptionCorpus.flag
import com.exerinity.ex3.corpus.ReplyCorpus.{NoResults, defer, no_results}
import com.exerinity.ex3.services.{HttpJson, UrlCodec}
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}
import net.dv8tion.jda.api.utils.data.DataObject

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
    with_key(event, ctx.config.weatherApiKey, "Weather API key") { apiKey =>
      val query = event.getOption("location").getAsString
      defer(event, ctx, NoResults, flag(event, "ephemeral"))(lookup(event, query, UrlCodec.encode(query), apiKey))
    }

  private def lookup(event: SlashCommandInteractionEvent, query: String, enc: String, apiKey: String): Unit =
    val data =
      DataObject.fromJson(
        HttpJson
          .get(s"https://api.openweathermap.org/data/2.5/weather?q=$enc&appid=$apiKey&units=metric")
          .body()
      )
    if data.getInt("cod", 200) == 404 then no_results(event)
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
