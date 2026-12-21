package com.exerinity.ex3.commands.tools

import com.exerinity.ex3.commands.ContextMenuCommand
import com.exerinity.ex3.corpus.Corpus
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.MessageContextInteractionEvent
import net.dv8tion.jda.api.interactions.commands.build.Commands

import java.awt.Color

object TranslateToEnglishContextCommand extends ContextMenuCommand:

  def name: String = "Translate to English"

  def data = Commands.message("Translate to English")

  def execute(
      event: MessageContextInteractionEvent | net.dv8tion.jda.api.events.interaction.command.UserContextInteractionEvent,
      ctx: Corpus
  ): Unit =
    event match
      case e: MessageContextInteractionEvent => run(e, ctx)
      case _                                 => ()

  private def run(event: MessageContextInteractionEvent, ctx: Corpus): Unit =
    val msg = event.getTarget
    val parts = scala.collection.mutable.ArrayBuffer[String]()
    Option(msg.getContentRaw).filter(_.trim.nonEmpty).foreach(parts += _.trim)
    import scala.jdk.CollectionConverters._
    msg.getEmbeds.asScala.foreach { emb =>
      Option(emb.getDescription).filter(_.trim.nonEmpty).foreach(parts += _.trim)
    }
    val text = parts.mkString("\n\n").trim
    if text.isEmpty then
      event
        .replyEmbeds(
          EmbedBuilder()
            .setColor(Color.RED)
            .setDescription(
              "This message doesn't appear to have any text or I cannot see it :no_entry:"
            )
            .build()
        )
        .setEphemeral(true)
        .queue()
    else
      (ctx.config.cloudflareApiKey, ctx.config.cloudflareAccountId) match
        case (None, _) | (_, None) =>
          event.replyEmbeds(red("Cloudflare credentials are not configured :x:")).setEphemeral(true).queue()
        case (Some(apiKey), Some(accountId)) =>
          event.deferReply().queue(
            _ =>
              TranslateLogic.translate(apiKey, accountId, text, "auto", "en", contextMenu = true) match
                case TranslateLogic.TranslateOutcome.Ok(r) =>
                  event.getHook.editOriginal(r.translation).queue()
                case TranslateLogic.TranslateOutcome.ShowRaw(raw) =>
                  event.getHook.editOriginal(raw).queue()
                case TranslateLogic.TranslateOutcome.Fail(content) =>
                  if content.contains('\n') || content.length > 150 then
                    event.getHook.editOriginal(content).queue()
                  else event.getHook.editOriginalEmbeds(red(content)).queue()
            ,
            _.printStackTrace()
          )

  private def red(text: String) = EmbedBuilder().setColor(Color.RED).setDescription(text).build()
