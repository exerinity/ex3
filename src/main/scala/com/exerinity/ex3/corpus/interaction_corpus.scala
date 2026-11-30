package com.exerinity.ex3.corpus

import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.callbacks.IReplyCallback

import java.awt.Color

object InteractionCorpus:

  val NotFoundMessage: String =
    "Command not found - you may have triggered a recently removed command. Refresh your client?"

  def guildLabel(
      guildName: Option[String],
      guildId: Option[String]
  ): String =
    (guildName, guildId) match
      case (Some(name), Some(id)) => s"$name ($id)"
      case _                        => "DM"

  def guildLabel(event: SlashCommandInteractionEvent): String =
    if event.isFromGuild then guildLabel(Some(event.getGuild.getName), Some(event.getGuild.getId))
    else "DM"

  def guildLabel(event: net.dv8tion.jda.api.events.interaction.command.GenericContextInteractionEvent[
        ?
      ]): String =
    if event.isFromGuild then guildLabel(Some(event.getGuild.getName), Some(event.getGuild.getId))
    else "DM"

  def replyEphemeral(interaction: IReplyCallback, content: String): Unit =
    if !interaction.isAcknowledged then
      interaction.reply(content).setEphemeral(true).queue()

  def replyErrorEmbed(interaction: IReplyCallback): Unit =
    if !interaction.isAcknowledged then
      val embed = EmbedBuilder()
        .setColor(Color.RED)
        .setDescription("Something went wrong :thinking:")
        .build()
      interaction.replyEmbeds(embed).setEphemeral(true).queue()
