package com.exerinity.ex3.commands.media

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

object CountryCommand extends SlashCommand:

  def name: String = "country"

  def data =
    Commands
      .slash(name, "🟪 MEDIA: get info on a country")
      .addOptions(OptionData(OptionType.STRING, "country", "the country", true))

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    event.deferReply().queue(
      _ =>
        ctx.config.restCountriesApiKey match
          case None =>
            event.getHook
              .editOriginalEmbeds(
                EmbedBuilder().setColor(Color.RED).setDescription("REST Countries API key is not configured :x:").build()
              )
              .queue()
          case Some(apiKey) =>
            val country = event.getOption("country").getAsString
            val enc = URLEncoder.encode(country, StandardCharsets.UTF_8)
            try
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
                val borders = country_data.getArray("borders")
                val list = (0 until borders.length()).map(borders.getString).mkString(", ")
                embed.addField("Borders", s"$list ", false)
              if !country_data.isNull("languages") then
                val languages = country_data.getArray("languages")
                val list = (0 until languages.length())
                  .map(index => languages.getObject(index).getString("name", ""))
                  .filter(_.nonEmpty)
                  .mkString(", ")
                if list.nonEmpty then embed.addField("Languages", list + " ", true)
              if !country_data.isNull("capitals") then
                val capitals = country_data.getArray("capitals")
                if !capitals.isEmpty then
                  embed.addField("Capital", capitals.getObject(0).getString("name", "") + " ", true)
              if !country_data.isNull("currencies") then
                val currencies = country_data.getArray("currencies")
                val codes = (0 until currencies.length()).map(index => currencies.getObject(index).getString("code", ""))
                val currency_codes = codes.filter(_.nonEmpty).mkString(", ")
                if currency_codes.nonEmpty then embed.addField("Currency", currency_codes + " ", true)
              val area = country_data.getObject("area")
              if area != null && !area.isNull("kilometers") then
                embed.addField("Area", f"${area.getDouble("kilometers", 0.0)}%,.0f km²", true)
              val demonyms = country_data.getObject("demonyms")
              if demonyms != null && demonyms.hasKey("eng") && !demonyms.isNull("eng") then
                embed.addField("Demonym", demonyms.getObject("eng").getString("m", "") + " ", true)
              embed.addField("Landlocked", if country_data.getBoolean("landlocked", false) then "Yes" else "No", true)
              if !country_data.isNull("tlds") then
                embed.addField("TLD", country_data.getArray("tlds").getString(0) + " ", true)
              val memberships = country_data.getObject("memberships")
              if memberships != null then
                embed.addField("United Nations member", if memberships.getBoolean("un", false) then "Yes" else "No", true)
              val date = country_data.getObject("date")
              if date != null then
                embed.addField("First day of the week", date.getString("start_of_week", "") + " ", true)
              val links = country_data.getObject("links")
              if links != null then
                embed.addField(
                  "Maps",
                  s"[Google Maps](${links.getString("google_maps", "https://null")})\n[OpenStreetMap](${links.getString("open_street_maps", "https://null")})",
                  true
                )
              if !country_data.isNull("population") then
                embed.addField("Population", f"${country_data.getLong("population", 0L)}%,d ", true)
              val flag = country_data.getObject("flag")
              if flag != null then embed.setThumbnail(flag.getString("url_png", ""))
              event.getHook.editOriginalEmbeds(embed.build()).queue()
            catch
              case error: Throwable =>
                error.printStackTrace()
                event.getHook
                  .editOriginalEmbeds(
                    EmbedBuilder().setColor(Color.RED).setDescription("Failed loading data for that country").build()
                  )
                  .queue()
      ,
      _.printStackTrace()
    )
