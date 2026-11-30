package com.exerinity.ex3.commands.tools

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.entities.channel.concrete.TextChannel
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}

import java.awt.Color
import java.time.format.DateTimeFormatter

object ChannelCommand extends SlashCommand:

  def name: String = "channel"

  def data =
    Commands
      .slash(name, "🟩 TOOLS: get channel info")
      .addOptions(OptionData(OptionType.CHANNEL, "channel", "the channel to get info on", false))

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    if !event.isFromGuild then
      event
        .replyEmbeds(red("This command can only be used in a server I am in :no_entry:"))
        .setEphemeral(true)
        .queue()
      return
    val ch =
      Option(event.getOption("channel"))
        .map(_.getAsChannel)
        .getOrElse(event.getChannel)
    ch match
      case tc: TextChannel =>
        val embed = EmbedBuilder().setTitle(s"#${tc.getName}").setColor(ExerinityCorpus.Accent)
        Option(tc.getTopic).filter(_.nonEmpty).foreach(embed.setDescription)
        embed.addField("ID", tc.getId, false)
        embed.addField("Type", tc.getType.name(), false)
        embed.addField(
          "Created at",
          DateTimeFormatter.RFC_1123_DATE_TIME.format(tc.getTimeCreated),
          false
        )
        embed.addField("Age restricted", if tc.isNSFW then "Yes" else "No", false)
        embed.addField(
          "Link",
          s"https://discord.com/channels/${event.getGuild.getId}/${tc.getId}",
          false
        )
        embed.addField("Mention", tc.getAsMention, false)
        val slow = tc.getSlowmode
        if slow > 0 then
          val hours = slow / 3600
          val minutes = (slow % 3600) / 60
          val seconds = slow % 60
          val label =
            if hours > 0 then s"$hours hours"
            else if minutes > 0 then s"$minutes minutes"
            else s"$seconds seconds"
          embed.addField("Slowmode", label, false)
        event.replyEmbeds(embed.build()).queue()
      case _ =>
        event.replyEmbeds(red("Channel not found :no_entry:")).queue()

  private def red(text: String) = EmbedBuilder().setColor(Color.RED).setDescription(text).build()
