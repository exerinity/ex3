package com.exerinity.ex3.commands.tools

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.services.DurationMs
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.entities.channel.middleman.MessageChannel
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}

import java.awt.Color
import scala.collection.mutable
import scala.jdk.CollectionConverters._

object DeadMembersCommand extends SlashCommand:

  def name: String = "dead-members"

  def data =
    Commands
      .slash(name, "🟩 TOOLS: find inactive members by their last message")
      .addOptions(
        OptionData(OptionType.STRING, "period", "period of inactivity (e.g., 30d, 7d, 12h)", true),
        OptionData(
          OptionType.BOOLEAN,
          "all-channels",
          "scan across all text channels (slower, but more accurate)"
        )
      )

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    if !event.isFromGuild then
      event
        .replyEmbeds(
          EmbedBuilder().setColor(Color.RED).setDescription("This command can only be used in a server I'm in :no_entry:").build()
        )
        .setEphemeral(true)
        .queue()
      return
    val periodStr = event.getOption("period").getAsString
    val scanAll = Option(event.getOption("all-channels")).exists(_.getAsBoolean)
    DurationMs.parse(periodStr) match
      case None =>
        event.replyEmbeds(EmbedBuilder().setColor(Color.RED).setDescription("Invalid date").build()).queue()
      case Some(periodMs) =>
        val guild = event.getGuild
        if guild.getMemberCount > 5000 then
          event
            .replyEmbeds(
              EmbedBuilder()
                .setColor(Color.RED)
                .setDescription("This server is too large to calculate, sorry :(")
                .setFooter("The maximum member count is 5000")
                .build()
            )
            .queue()
        else
          val footerText =
            if scanAll then "All text channels will be scanned" else "Only this channel will be scanned"
          event
            .replyEmbeds(
              EmbedBuilder().setColor(Color.YELLOW).setDescription("Crunching numbers...").setFooter(footerText).build()
            )
            .queue(
              _ =>
                new Thread(() => runScan(event, guild, periodMs, periodStr, scanAll)).start()
              ,
              _.printStackTrace()
            )

  private def runScan(
      event: SlashCommandInteractionEvent,
      guild: net.dv8tion.jda.api.entities.Guild,
      periodMs: Long,
      periodStr: String,
      scanAll: Boolean
  ): Unit =
    try
      val cutoff = System.currentTimeMillis() - periodMs
      val lastActive = mutable.HashMap.empty[String, Long]
      def scanChannel(channel: MessageChannel): Unit =
        channel match
          case tc: net.dv8tion.jda.api.entities.channel.concrete.TextChannel if tc.canTalk() =>
            var scanned = 0
            val iter = tc.getIterableHistory().iterator()
            while iter.hasNext && scanned < 5000 do
              val msg = iter.next()
              val prev = lastActive.getOrElse(msg.getAuthor.getId, 0L)
              val ts = msg.getTimeCreated.toInstant.toEpochMilli
              if ts > prev then lastActive.update(msg.getAuthor.getId, ts)
              scanned += 1
          case _ => ()

      if scanAll then
        guild.getTextChannels.asScala.foreach(scanChannel)
      else scanChannel(event.getChannel)

      guild.loadMembers().get()

      val inactive = guild.getMembers.asScala
        .filterNot(_.getUser.isBot)
        .map { m =>
          val last = lastActive.getOrElse(m.getId, 0L)
          (m.getId, last)
        }
        .filter { case (_, last) => last < cutoff || last == 0L }
        .sortBy { case (_, last) => if last == 0L then Long.MaxValue else last }
        .take(50)
        .toSeq

      if inactive.isEmpty then
        event.getHook
          .editOriginalEmbeds(
            EmbedBuilder().setColor(Color.GREEN).setDescription("No inactive members found, great success!").build()
          )
          .queue()
      else
        val desc = inactive.zipWithIndex
          .map { case ((id, last), i) =>
            val rel =
              if last > 0 then s"<t:${last / 1000}:R>" else "never"
            s"**${i + 1}.** <@$id>: last message was $rel"
          }
          .mkString("\n")
          .take(3900)
        val embed = EmbedBuilder()
          .setTitle(s"Members inactive for more than ${DurationMs.describeLong(periodMs)}")
          .setColor(ExerinityCorpus.Accent)
          .setDescription(desc)
          .setFooter(
            s"${inactive.length} inactive of ${guild.getMemberCount} total\n${Math.round(inactive.length.toDouble / guild.getMemberCount * 100)}% of members here are inactive"
          )
          .build()
        event.getHook.editOriginalEmbeds(embed).queue()
    catch
      case _: Throwable =>
        event.getHook
          .editOriginalEmbeds(EmbedBuilder().setColor(Color.RED).setDescription("Messages failed to load").build())
          .queue()
