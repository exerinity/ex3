package com.exerinity.ex3.commands.tools

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.corpus.GuardCorpus.with_key
import com.exerinity.ex3.corpus.OptionCorpus.flag
import com.exerinity.ex3.corpus.ReplyCorpus.defer
import com.exerinity.ex3.services.{HttpJson, UrlCodec}
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}
import net.dv8tion.jda.api.utils.data.DataObject

import java.awt.Color

object NumberCommand extends SlashCommand:

  def name: String = "number"

  def data =
    Commands
      .slash(name, "🟩 TOOLS: get info on a phone number")
      .addOptions(
        OptionData(
          OptionType.STRING,
          "number",
          "the full number including country and area code, eg, 12345678908 for +1 (234) 567-8908",
          true
        ),
        OptionData(
          OptionType.BOOLEAN,
          "ephemeral",
          "to reply as \"only you can see this message\"",
          false
        )
      )

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    with_key(event, ctx.config.abstractApiKey, "Abstract API key", ephemeral = true) { key =>
      val encoded = UrlCodec.encode(event.getOption("number").getAsString)
      val url = s"https://phoneintelligence.abstractapi.com/v1/?api_key=$key&phone=$encoded"
      defer(event, ctx, "Could not look up that number", flag(event, "ephemeral"))(lookup(event, url))
    }

  private def lookup(event: SlashCommandInteractionEvent, url: String): Unit =
    val response = HttpJson.get(url)
    val data = DataObject.fromJson(response.body())
    val valid =
      !data.isNull("phone_validation") && data.getObject("phone_validation").getBoolean("is_valid")
    if !valid then
      val invalid = EmbedBuilder()
        .setTitle("Invalid number")
        .setDescription(
          """Here's an example format:
            |
            |For Canada, US, and other Caribbean nations, which is +1:
            |- +1 234 567-8900 will be 12345678900.
            |For Australia, which is +61:
            |- +61 123 456 789 will be 6123456789.
            |For Sweden, which is +46:
            |- +46 70 123 45 67 will be 46701234567.
            |
            |Basically, just take the full international number, and remove the plus, any brackets and dashes.""".stripMargin
        )
        .setColor(Color.RED)
        .build()
      event.getHook.editOriginalEmbeds(invalid).queue()
    else
      val fmt = data.getObject("phone_format")
      val loc = data.getObject("phone_location")
      val car = data.getObject("phone_carrier")
      val region = if loc.isNull("region") then "" else loc.getString("region")
      val country = loc.getString("country_name", "?")
      val flag = loc.getString("country_code", "xx").toLowerCase
      val carrier = car.getString("name", "Unknown")
      val lineType = car.getString("line_type", "unknown").toUpperCase
      val embed = EmbedBuilder()
        .setColor(ExerinityCorpus.Accent)
        .addField(
          "Number",
          s"Local: ${fmt.getString("national", "?")}\nInternational: ${fmt.getString("international", "?")}",
          false
        )
        .addField("Location", s"$region, $country :flag_$flag:", false)
        .addField("Carrier", carrier, false)
        .addField("Type", lineType, false)
        .build()
      event.getHook.editOriginalEmbeds(embed).queue()
