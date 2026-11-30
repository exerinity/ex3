package com.exerinity.ex3.commands.misc

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}

import java.awt.Color

object RepeatCommand extends SlashCommand:

  def name: String = "repeat"

  def data =
    Commands
      .slash(name, "🟥 MISC: repeats your message")
      .addOptions(
        OptionData(OptionType.STRING, "content", "content to repeat", true),
        OptionData(OptionType.BOOLEAN, "ephemeral", "whether the response should be ephemeral", false)
      )

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    val content = event.getOption("content").getAsString
    if content.length > 4095 then
      event
        .replyEmbeds(EmbedBuilder().setColor(Color.RED).setDescription("Content must be less than 4096 characters :no_entry:").build())
        .setEphemeral(true)
        .queue()
    else
      val ephemeral = Option(event.getOption("ephemeral")).exists(_.getAsBoolean)
      val embed = EmbedBuilder()
        .setColor(ExerinityCorpus.Accent)
        .setAuthor(event.getUser.getName, null, event.getUser.getEffectiveAvatarUrl)
        .setDescription(content)
        .build()
      event.replyEmbeds(embed).setEphemeral(ephemeral).queue()
