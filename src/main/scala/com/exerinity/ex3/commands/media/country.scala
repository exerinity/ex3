package com.exerinity.ex3.commands.media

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

object CountryCommand extends SlashCommand:

  def name: String = "country"

  def data =
    Commands
      .slash(name, "🟪 MEDIA: get info on a country")
      .addOptions(OptionData(OptionType.STRING, "country", "the country", true))

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    event.deferReply().queue(
      _ =>
        val country = event.getOption("country").getAsString
        val enc = URLEncoder.encode(country, StandardCharsets.UTF_8)
        try
          val arr = DataArray.fromJson(HttpJson.get(s"https://restcountries.com/v3.1/name/$enc").body())
          if arr == null || arr.isEmpty then throw new RuntimeException("empty")
          val c = arr.getObject(0)
          val name = c.getObject("name")
          val embed = EmbedBuilder()
            .setColor(ExerinityCorpus.Accent)
            .setAuthor(name.getString("common", "Not available"))
            .setFooter(
              s"CCA2: ${c.getString("cca2", "")} CCN3: ${c.getString("ccn3", "")} CCA3: ${c.getString("cca3", "")} CIOC: ${c.getString("cioc", "")}"
            )
            .setTitle(name.getString("official", "Not available"))
          if !c.isNull("region") || !c.isNull("subregion") then
            embed.addField(
              "Region",
              s"${c.getString("region", "Not available")} (${c.getString("subregion", "Not available")})",
              false
            )
          if !c.isNull("borders") then
            val borders = c.getArray("borders")
            val list = (0 until borders.length()).map(borders.getString).mkString(", ")
            embed.addField("Borders", s"$list ", false)
          if !c.isNull("languages") then
            val langs = c.getObject("languages")
            import scala.jdk.CollectionConverters._
            embed.addField("Languages", langs.keys().asScala.map(langs.getString(_)).mkString(", ") + " ", true)
          if !c.isNull("capital") then
            embed.addField("Capital", c.getArray("capital").getString(0) + " ", true)
          if !c.isNull("currencies") then
            import scala.jdk.CollectionConverters._
            embed.addField("Currency", c.getObject("currencies").keys().asScala.mkString(", ") + " ", true)
          if !c.isNull("area") then embed.addField("Area", f"${c.getDouble("area", 0.0)}%,.0f km²", true)
          val demonyms = c.getObject("demonyms")
          if demonyms != null && demonyms.getObject("eng") != null then
            embed.addField("Demonym", demonyms.getObject("eng").getString("m", "") + " ", true)
          embed.addField("Landlocked", if c.getBoolean("landlocked", false) then "Yes" else "No", true)
          if !c.isNull("tld") then embed.addField("TLD", c.getArray("tld").getString(0) + " ", true)
          embed.addField("United Nations member", if c.getBoolean("unMember", false) then "Yes" else "No", true)
          if !c.isNull("startOfWeek") then embed.addField("First day of the week", c.getString("startOfWeek", "") + " ", true)
          val maps = c.getObject("maps")
          if maps != null then
            embed.addField(
              "Maps",
              s"[Google Maps](${maps.getString("googleMaps", "https://null")})\n[OpenStreetMap](${maps.getString("openStreetMaps", "https://null")})",
              true
            )
          if !c.isNull("population") then
            embed.addField("Population", f"${c.getLong("population", 0L)}%,d ", true)
          val flags = c.getObject("flags")
          if flags != null then embed.setThumbnail(flags.getString("png", ""))
          event.getHook.editOriginalEmbeds(embed.build()).queue()
        catch
          case _: Throwable =>
            event.getHook
              .editOriginalEmbeds(
                EmbedBuilder().setColor(Color.RED).setDescription("Failed loading data for that country").build()
              )
              .queue()
      ,
      _.printStackTrace()
    )
