package com.exerinity.ex3.commands.media

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.services.HttpJson
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}
import net.dv8tion.jda.api.utils.FileUpload
import net.dv8tion.jda.api.utils.data.DataObject

import java.awt.Color
import java.util.Base64

object TtsCommand extends SlashCommand:

  def name: String = "tts"

  def data =
    Commands
      .slash(name, "🟪 MEDIA: generate text-to-speech audio")
      .addOptions(
        OptionData(OptionType.STRING, "text", "the text to convert to speech", true).setMinLength(6)
      )

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    (ctx.config.cloudflareApiKey, ctx.config.cloudflareAccountId) match
      case (None, _) | (_, None) =>
        event.replyEmbeds(red("Cloudflare TTS is not configured :x:")).queue()
      case (Some(apiKey), Some(accountId)) =>
        event.replyEmbeds(EmbedBuilder().setColor(Color.YELLOW).setDescription("Generating...").build()).queue(
          _ =>
            val start = System.currentTimeMillis()
            val text = event.getOption("text").getAsString
            try
              val body = s"""{"prompt":${escapeJson(text)},"lang":"en"}"""
              val resp =
                HttpJson.postJsonWithResponse(
                  s"https://api.cloudflare.com/client/v4/accounts/$accountId/ai/run/@cf/myshell-ai/melotts",
                  body,
                  headers = Map("Authorization" -> s"Bearer $apiKey")
                )
              val data = DataObject.fromJson(resp.body())
              if resp.statusCode() >= 400 || !data.getBoolean("success", false) then throw new RuntimeException("tts failed")
              val audioBase64 = data.getObject("result").getString("audio", "")
              if audioBase64.isEmpty then throw new RuntimeException("no audio")
              val bytes = Base64.getDecoder.decode(audioBase64)
              val elapsed = System.currentTimeMillis() - start
              val embed =
                EmbedBuilder().setColor(ExerinityCorpus.Accent).setDescription(s"took $elapsed ms").build()
              event.getHook
                .editOriginalEmbeds(embed)
                .setFiles(FileUpload.fromData(bytes, "tts.mp3"))
                .queue()
            catch
              case _: Throwable =>
                event.getHook.editOriginalEmbeds(red("Generation failed :no_entry:")).queue()
          ,
          _.printStackTrace()
        )

  private def escapeJson(text: String): String =
    "\"" + text
      .replace("\\", "\\\\")
      .replace("\"", "\\\"")
      .replace("\n", "\\n")
      .replace("\r", "\\r") + "\""

  private def red(text: String) = EmbedBuilder().setColor(Color.RED).setDescription(text).build()
