package com.exerinity.ex3.commands.media

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.corpus.GuardCorpus.with_key
import com.exerinity.ex3.corpus.ReplyCorpus.defer
import com.exerinity.ex3.services.{HttpJson, Json, UrlCodec}
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}
import net.dv8tion.jda.api.utils.data.DataObject

object CountryCommand extends SlashCommand:

  def name: String = "country"

  def data =
    Commands
      .slash(name, "🟪 MEDIA: get info on a country")
      .addOptions(OptionData(OptionType.STRING, "country", "the country", true))

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    with_key(event, ctx.config.restCountriesApiKey, "REST Countries API key") { apiKey =>
      defer(event, ctx, "Failed loading data for that country")(lookup(event, apiKey))
    }

  private def lookup(event: SlashCommandInteractionEvent, apiKey: String): Unit =
    val enc = UrlCodec.encode(event.getOption("country").getAsString)
    val response = HttpJson.get(
      s"https://api.restcountries.com/countries/v5/names.common/$enc",
      headers = Map("Authorization" -> s"Bearer $apiKey")
    )
    if response.statusCode() < 200 || response.statusCode() >= 300 then
      throw new RuntimeException(s"REST Countries returned ${response.statusCode()}")
    val body = DataObject.fromJson(response.body())
    val countries = body.getObject("data").getArray("objects")
    if countries == null || countries.isEmpty then throw new RuntimeException("empty")
    val country_data = countries.getObject(0)
    val names = country_data.getObject("names")
    val codes = country_data.getObject("codes")
    val embed = EmbedBuilder()
      .setColor(ExerinityCorpus.Accent)
      .setAuthor(names.getString("common", "Not available"))
      .setFooter(
        s"CCA2: ${codes.getString("alpha_2", "")} CCN3: ${codes.getString("ccn3", "")} CCA3: ${codes.getString("alpha_3", "")} CIOC: ${codes.getString("cioc", "")}"
      )
      .setTitle(names.getString("official", "Not available"))
    if !country_data.isNull("region") || !country_data.isNull("subregion") then
      embed.addField(
        "Region",
        s"${country_data.getString("region", "Not available")} (${country_data.getString("subregion", "Not available")})",
        false
      )
    if !country_data.isNull("borders") then
      embed.addField("Borders", s"${Json.strings(country_data.getArray("borders")).mkString(", ")} ", false)
    if !country_data.isNull("languages") then
      val list = Json.objects(country_data.getArray("languages")).flatMap(Json.opt_string(_, "name")).mkString(", ")
      if list.nonEmpty then embed.addField("Languages", list + " ", true)
    if !country_data.isNull("capitals") then
      val capitals = country_data.getArray("capitals")
      if !capitals.isEmpty then
        embed.addField("Capital", capitals.getObject(0).getString("name", "") + " ", true)
    if !country_data.isNull("currencies") then
      val list = Json.objects(country_data.getArray("currencies")).flatMap(Json.opt_string(_, "code")).mkString(", ")
      if list.nonEmpty then embed.addField("Currency", list + " ", true)
    Json.opt_object(country_data, "area").filterNot(_.isNull("kilometers")).foreach { area =>
      embed.addField("Area", f"${area.getDouble("kilometers", 0.0)}%,.0f km²", true)
    }
    Json.opt_object(country_data, "demonyms").flatMap(Json.opt_object(_, "eng")).foreach { eng =>
      embed.addField("Demonym", eng.getString("m", "") + " ", true)
    }
    embed.addField("Landlocked", if country_data.getBoolean("landlocked", false) then "Yes" else "No", true)
    Json.strings(country_data, "tlds").headOption.foreach(tld => embed.addField("TLD", tld + " ", true))
    Json.opt_object(country_data, "memberships").foreach { memberships =>
      embed.addField("United Nations member", if memberships.getBoolean("un", false) then "Yes" else "No", true)
    }
    Json.opt_object(country_data, "date").foreach { date =>
      embed.addField("First day of the week", date.getString("start_of_week", "") + " ", true)
    }
    Json.opt_object(country_data, "links").foreach { links =>
      embed.addField(
        "Maps",
        s"[Google Maps](${links.getString("google_maps", "https://null")})\n[OpenStreetMap](${links.getString("open_street_maps", "https://null")})",
        true
      )
    }
    if !country_data.isNull("population") then
      embed.addField("Population", f"${country_data.getLong("population", 0L)}%,d ", true)
    Json.opt_object(country_data, "flag").flatMap(Json.opt_string(_, "url_png")).foreach(embed.setThumbnail(_))
    event.getHook.editOriginalEmbeds(embed.build()).queue()
