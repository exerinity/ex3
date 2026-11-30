package com.exerinity.ex3.commands.misc

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}
import net.dv8tion.jda.api.utils.FileUpload

import java.awt.Color
import java.awt.image.BufferedImage
import java.io.ByteArrayOutputStream
import javax.imageio.ImageIO

object ColourCommand extends SlashCommand:

  private val HexPattern = "^#([A-Fa-f0-9]{6}|[A-Fa-f0-9]{3})$".r
  private val imageSize = 256

  def name: String = "colour"

  def data =
    Commands
      .slash(name, "🟥 MISC: get a colour based on its hex")
      .addOptions(OptionData(OptionType.STRING, "hex", "the hex code of the colour", true))

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    val hex = event.getOption("hex").getAsString
    hex match
      case HexPattern(_) =>
        val colour = Color.decode(hex)
        val fileName = s"${hex.drop(1).toLowerCase}.png"
        val png = swatchPng(colour, imageSize)
        val embed = EmbedBuilder()
          .setColor(colour)
          .setTitle(hex)
          .setImage(s"attachment://$fileName")
          .setFooter("Colour")
          .setTimestamp(java.time.Instant.now())
          .build()
        event.replyEmbeds(embed).addFiles(FileUpload.fromData(png, fileName)).queue()
      case _ =>
        event.replyEmbeds(EmbedBuilder().setColor(Color.RED).setDescription("That hex code is invalid :no_entry:").build()).queue()

  private def swatchPng(colour: Color, size: Int): Array[Byte] =
    val image = new BufferedImage(size, size, BufferedImage.TYPE_INT_RGB)
    val graphics = image.createGraphics()
    try
      graphics.setColor(colour)
      graphics.fillRect(0, 0, size, size)
    finally graphics.dispose()
    val out = new ByteArrayOutputStream()
    ImageIO.write(image, "png", out)
    out.toByteArray
