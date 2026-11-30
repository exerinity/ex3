package com.exerinity.ex3.commands.tools

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}

import java.awt.Color

object MorseCommand extends SlashCommand:

  def name: String = "morse"

  private val chart = Map(
    "A" -> ".-", "B" -> "-...", "C" -> "-.-.", "D" -> "-..", "E" -> ".", "F" -> "..-.",
    "G" -> "--.", "H" -> "....", "I" -> "..", "J" -> ".---", "K" -> "-.-", "L" -> ".-..",
    "M" -> "--", "N" -> "-.", "O" -> "---", "P" -> ".--.", "Q" -> "--.-", "R" -> ".-.",
    "S" -> "...", "T" -> "-", "U" -> "..-", "V" -> "...-", "W" -> ".--", "X" -> "-..-",
    "Y" -> "-.--", "Z" -> "--..", "1" -> ".----", "2" -> "..---", "3" -> "...--", "4" -> "....-",
    "5" -> ".....", "6" -> "-....", "7" -> "--...", "8" -> "---..", "9" -> "----.", "0" -> "-----",
    "," -> "--..--", "." -> ".-.-.-", "?" -> "..--..", "/" -> "-..-.", "-" -> "-....-",
    "(" -> "-.--.", ")" -> "-.--.-", " " -> "/"
  )

  def data =
    Commands
      .slash(name, "🟩 TOOLS: convert text to morse code")
      .addOptions(OptionData(OptionType.STRING, "text", "text to convert", true))

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    val text = event.getOption("text").getAsString
    val morse = text.toUpperCase.toCharArray.map(c => chart.getOrElse(c.toString, "")).mkString(" ").trim
    if morse.length > 4095 then
      val embed =
        EmbedBuilder()
          .setColor(Color.RED)
          .setDescription("Resulting morse code is too long (max 4096 characters) :no_entry:")
          .build()
      event.replyEmbeds(embed).queue()
    else
      val embed = EmbedBuilder().setColor(ExerinityCorpus.Accent).setDescription(s"```$morse```").build()
      event.replyEmbeds(embed).queue()
