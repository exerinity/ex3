package com.exerinity.ex3.corpus

import net.dv8tion.jda.api.interactions.Interaction
import net.dv8tion.jda.api.interactions.callbacks.IReplyCallback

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

  def guildLabel(event: Interaction): String =
    val guild = Option(event.getGuild)
    guildLabel(guild.map(_.getName), guild.map(_.getId))

  def replyEphemeral(interaction: IReplyCallback, content: String): Unit =
    if !interaction.isAcknowledged then
      interaction.reply(content).setEphemeral(true).queue()

  def replyErrorEmbed(interaction: IReplyCallback): Unit =
    if !interaction.isAcknowledged then
      ReplyCorpus.deny(interaction, ReplyCorpus.DefaultFailure, ephemeral = true)
