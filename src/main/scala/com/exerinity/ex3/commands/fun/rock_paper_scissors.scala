package com.exerinity.ex3.commands.`fun`

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}

import scala.util.Random

object RockPaperScissorsCommand extends SlashCommand:

  def name: String = "rock-paper-scissors"

  private val choices = Seq("rock", "paper", "scissors")

  def data =
    Commands
      .slash(name, "🟨 FUN: name speaks for itself... i think")
      .addOptions(
        OptionData(OptionType.STRING, "choice", "your weapon of mass-destruction", true)
          .addChoice("Rock", "rock")
          .addChoice("Paper", "paper")
          .addChoice("Scissors", "scissors")
      )

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    val player = event.getOption("choice").getAsString
    val bot = choices(Random.nextInt(choices.length))
    val result = winner(player, bot)

    event.reply(s"You chose $player, I chose $bot. $result.").queue()

  private def winner(a: String, b: String): String =
    if a == b then "Tie"
    else if (a == "rock" && b == "scissors") ||
        (a == "paper" && b == "rock") ||
        (a == "scissors" && b == "paper")
    then "You win"
    else "I win"
