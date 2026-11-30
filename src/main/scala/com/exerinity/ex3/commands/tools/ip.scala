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

object IpCommand extends SlashCommand:

  def name: String = "ip"

  def data =
    Commands
      .slash(name, "🟩 TOOLS: get info on an ip address")
      .addOptions(OptionData(OptionType.STRING, "address", "the address", true))

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    ctx.config.abstractApiKey match
      case None =>
        event.replyEmbeds(red("Abstract API key is not configured :x:")).queue()
      case Some(key) =>
        val ip = event.getOption("address").getAsString
        val enc = URLEncoder.encode(ip, StandardCharsets.UTF_8)
        try
          val data =
            DataObject.fromJson(
              HttpJson
                .get(
                  s"https://ip-intelligence.abstractapi.com/v1/?api_key=$key&ip_address=$enc"
                )
                .body()
            )
          if data.hasKey("error") then event.replyEmbeds(red("That IP is invalid :no_entry:")).queue()
          else
            val security =
              if data.isNull("security") then DataObject.empty() else data.getObject("security")
            val asn = if data.isNull("asn") then DataObject.empty() else data.getObject("asn")
            val company =
              if data.isNull("company") then DataObject.empty() else data.getObject("company")
            val location =
              if data.isNull("location") then DataObject.empty() else data.getObject("location")
            val timezone =
              if data.isNull("timezone") then DataObject.empty() else data.getObject("timezone")
            val currency =
              if data.isNull("currency") then DataObject.empty() else data.getObject("currency")
            val domainsObj =
              if data.isNull("domains") then DataObject.empty() else data.getObject("domains")
            val domainsArr: DataArray =
              if domainsObj.isNull("domains") then DataArray.empty()
              else domainsObj.getArray("domains")
            val domainList =
              if domainsArr == null || domainsArr.isEmpty then "None"
              else
                val names = (0 until domainsArr.length()).map(i => domainsArr.getString(i))
                val head = names.take(10).mkString(", ")
                if names.length > 10 then s"$head, +${names.length - 10} more" else head
            val embed = EmbedBuilder()
              .setTitle(data.getString("ip_address", ip))
              .setColor(ExerinityCorpus.Accent)
              .addField(
                "Security",
                s"VPN? ${security.getBoolean("is_vpn")}\nProxy? ${security.getBoolean("is_proxy")}\nTor? ${security.getBoolean("is_tor")}\nHosting? ${security.getBoolean("is_hosting")}\nRelay? ${security.getBoolean("is_relay")}\nMobile: ${security.getBoolean("is_mobile")}\nAbuse: ${security.getBoolean("is_abuse")}",
                false
              )
              .addField(
                "ASN",
                s"ASN: ${asn.getString("asn", "")}\nName: ${asn.getString("name", "")}\nDomain: ${asn.getString("domain", "")}\nType: ${asn.getString("type", "")}",
                false
              )
              .addField(
                "Company",
                s"Name: ${company.getString("name", "")}\nDomain: ${company.getString("domain", "")}\nType: ${company.getString("type", "")}",
                false
              )
              .addField("Domains", domainList, false)
              .addField(
                "Location",
                s"City: ${location.getString("city", "")}\nRegion: ${location.getString("region", "")}\nCountry: ${location.getString("country", "")}\nContinent: ${location.getString("continent", "")}\nLongitude: ${location.getDouble("longitude", 0)}\nLatitude: ${location.getDouble("latitude", 0)}",
                false
              )
              .addField(
                "Timezone",
                s"Name: ${timezone.getString("name", "")}\nAbbreviation: ${timezone.getString("abbreviation", "")}\nUTC Offset: ${timezone.getString("utc_offset", "")}\nLocal Time: ${timezone.getString("local_time", "")}\nDST: ${timezone.getBoolean("is_dst")}",
                false
              )
              .addField(
                "Currency",
                s"Name: ${currency.getString("name", "")}\nCode: ${currency.getString("code", "")}\nSymbol: ${currency.getString("symbol", "")}",
                false
              )
              .build()
            event.replyEmbeds(embed).queue()
        catch
          case _: Throwable => event.replyEmbeds(red("No results :x:")).queue()

  private def red(text: String) = EmbedBuilder().setColor(Color.RED).setDescription(text).build()
