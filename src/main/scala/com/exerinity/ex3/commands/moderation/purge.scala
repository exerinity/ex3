package com.exerinity.ex3.commands.moderation

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.corpus.GuardCorpus.require_guild
import com.exerinity.ex3.corpus.ModerationCorpus.has_permission
import com.exerinity.ex3.corpus.ReplyCorpus.{defer, fail}
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.Permission
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}

import java.awt.Color
import java.util.concurrent.CompletableFuture
import scala.jdk.CollectionConverters.*

object PurgeCommand extends SlashCommand:

  def name: String = "purge"

  def data =
    Commands
      .slash(name, "🟧 MODERATION: purge messages")
      .addOptions(
        OptionData(OptionType.INTEGER, "amount", "Number of messages to delete (1-100)", true)
          .setMinValue(1)
          .setMaxValue(100)
      )

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    if !require_guild(event) then return
    defer(event, ctx) {
      if has_permission(event, Permission.MESSAGE_MANAGE, "manage messages") then purge(event)
    }

  private def purge(event: SlashCommandInteractionEvent): Unit =
    val amount = event.getOption("amount").getAsInt
    val channel = event.getChannel
    val start = System.currentTimeMillis()
    def failed(err: Throwable): Unit =
      val embed = EmbedBuilder()
        .setColor(Color.RED)
        .setDescription("Failed to delete messages")
        .addField("Error", Option(err.getMessage).getOrElse("unknown"), false)
        .build()
      event.getHook.editOriginalEmbeds(embed).queue()
    event.getHook.retrieveOriginal().queue(
      original =>
        channel.getHistoryBefore(original, amount).queue(
          history =>
            val list = history.getRetrievedHistory.asScala.toSeq
            if list.isEmpty then fail(event, "No messages found to delete")
            else
              val found =
                EmbedBuilder()
                  .setColor(Color.WHITE)
                  .setDescription(s"Found ${list.size} messages out of $amount... purging...")
                  .build()
              event.getHook.editOriginalEmbeds(found).queue { _ =>
                val futures = channel.purgeMessages(list.asJava).asScala.toSeq
                CompletableFuture.allOf(futures*).whenComplete { (_, err) =>
                  if err != null then failed(err)
                  else
                    val end = System.currentTimeMillis()
                    val done = EmbedBuilder()
                      .setColor(ExerinityCorpus.Accent)
                      .setDescription(s"Deleted ${list.size} messages successfully")
                      .setAuthor(s"@${event.getUser.getName}", null, event.getUser.getEffectiveAvatarUrl)
                      .setFooter(s"took ${end - start} ms")
                      .build()
                    event.getHook.editOriginalEmbeds(done).queue()
                }
              }
          ,
          failed
        ),
      failed
    )
