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
    val num = event.getOption("number").getAsString
    val ephemeral = Option(event.getOption("ephemeral")).exists(_.getAsBoolean)
    ctx.config.abstractApiKey match
      case None =>
        val embed =
          EmbedBuilder()
            .setColor(Color.RED)
            .setDescription("ABSTRACT is not configured on the bot")
            .build()
        event.replyEmbeds(embed).setEphemeral(true).queue()
      case Some(key) =>
        val encoded = URLEncoder.encode(num, StandardCharsets.UTF_8)
        val url = s"https://phoneintelligence.abstractapi.com/v1/?api_key=$key&phone=$encoded"
        try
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
            event.replyEmbeds(invalid).setEphemeral(true).queue()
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
            event.replyEmbeds(embed).setEphemeral(ephemeral).queue()
        catch
          case _: Throwable =>
            val embed =
              EmbedBuilder().setColor(Color.RED).setDescription("Could not look up that number").build()
            event.replyEmbeds(embed).setEphemeral(ephemeral).queue()
