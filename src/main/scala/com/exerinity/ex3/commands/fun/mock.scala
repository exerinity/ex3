package com.exerinity.ex3.commands.`fun`

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}

object MockCommand extends SlashCommand:

  def name: String = "mock"

  def data =
    Commands
      .slash(name, "🟨 FUN: mOcK sOmE tExT")
      .addOptions(OptionData(OptionType.STRING, "text", "tHe tExT tO mOcK", true))

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    replyWithText(event, event.getOption("text").getAsString)

  def replyWithText(event: SlashCommandInteractionEvent | net.dv8tion.jda.api.events.interaction.command.MessageContextInteractionEvent, text: String): Unit =
    val isContext = event.isInstanceOf[net.dv8tion.jda.api.events.interaction.command.MessageContextInteractionEvent]
    if text == null || text.isBlank then
      val msg =
        if isContext then "This message doesn't appear to have any text!"
        else "Invalid text"
      event match
        case e: SlashCommandInteractionEvent =>
          e.reply(msg).setEphemeral(true).queue()
        case e: net.dv8tion.jda.api.events.interaction.command.MessageContextInteractionEvent =>
          e.reply(msg).setEphemeral(true).queue()
    else if text.length < 3 then
      replyEphemeral(event, "Text must be longer than 3 characters")
    else if text.length > 700 then
      replyEphemeral(event, "Text must be shorter than 700 characters")
    else if !text.exists(_.isLetter) then
      replyEphemeral(event, "Text must contain letters, you can't uppercase numbers")
    else
      val eph = text.length > 250
      val mocked = MockLogic.mockText(text)
      try
        if eph then
          event match
            case e: SlashCommandInteractionEvent =>
              e
                .reply(
                  s":warning: **The text was too long (over 250 characters), so it is sent as ephemeral.**\n\n$mocked"
                )
                .setEphemeral(true)
                .queue()
            case e: net.dv8tion.jda.api.events.interaction.command.MessageContextInteractionEvent =>
              e
                .reply(
                  s":warning: **The text was too long (over 250 characters), so it is sent as ephemeral.**\n\n$mocked"
                )
                .setEphemeral(true)
                .queue()
        else
          event match
            case e: SlashCommandInteractionEvent => e.reply(mocked).queue()
            case e: net.dv8tion.jda.api.events.interaction.command.MessageContextInteractionEvent =>
              e.reply(mocked).queue()
      catch
        case _: Throwable =>
          replyEphemeral(event, "That failed - the input is probably too long.")

  private def replyEphemeral(
      event: SlashCommandInteractionEvent | net.dv8tion.jda.api.events.interaction.command.MessageContextInteractionEvent,
      content: String
  ): Unit =
    event match
      case e: SlashCommandInteractionEvent => e.reply(content).setEphemeral(true).queue()
      case e: net.dv8tion.jda.api.events.interaction.command.MessageContextInteractionEvent =>
        e.reply(content).setEphemeral(true).queue()
