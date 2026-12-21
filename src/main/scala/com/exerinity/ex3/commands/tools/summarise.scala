package com.exerinity.ex3.commands.tools

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.services.{CloudflareAi, HttpJson}
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.entities.Message
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}
import org.apache.pdfbox.Loader
import org.apache.pdfbox.text.PDFTextStripper

import java.awt.Color
import java.io.ByteArrayInputStream
import java.nio.charset.StandardCharsets
import javax.swing.text.rtf.RTFEditorKit

object SummariseCommand extends SlashCommand:

  def name: String = "summarise"

  private val allowedExt = Set(".txt", ".pdf", ".srt", ".vtt", ".lrc", ".rtf")

  def data =
    Commands
      .slash(name, "🟩 TOOLS: summarise text")
      .addOptions(
        OptionData(OptionType.STRING, "text", "the text to summarize"),
        OptionData(OptionType.ATTACHMENT, "file", "for articles, essays, anything in a text file or rich document")
      )

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    (ctx.config.cloudflareApiKey, ctx.config.cloudflareAccountId) match
      case (None, _) | (_, None) =>
        event.replyEmbeds(red("Cloudflare credentials are not configured :x:")).queue()
      case (Some(apiKey), Some(accountId)) =>
        event.deferReply().queue(
          _ =>
            val textOpt = Option(event.getOption("text")).map(_.getAsString)
            val fileOpt = Option(event.getOption("file")).map(_.getAsAttachment)
            if textOpt.isEmpty && fileOpt.isEmpty then
              event.getHook
                .editOriginalEmbeds(red("You must provide either text or a file to summarise :no_entry:"))
                .queue()
            else
              val input = fileOpt match
                case Some(file) => readFile(file)
                case None       => Right(textOpt.get)
              input match
                case Left(error) =>
                  event.getHook.editOriginalEmbeds(red(error)).queue()
                case Right(inputText) if inputText == null || inputText.trim.isEmpty =>
                  event.getHook.editOriginalEmbeds(red("Input text is empty :no_entry:")).queue()
                case Right(inputText) =>
                  summarize(event, apiKey, accountId, inputText)
          ,
          _.printStackTrace()
        )

  private def readFile(file: Message.Attachment): Either[String, String] =
    val name = file.getFileName.toLowerCase
    if !allowedExt.exists(name.endsWith) then Left("Allowed types are: .txt, .pdf, .srt, .vtt, .lrc, .rtf :no_entry:")
    else if file.getSize > 3 * 1024 * 1024 then Left("File size exceeds 3MB limit :no_entry:")
    else
      try
        val bytes = HttpJson.getBytes(file.getUrl).body()
        if name.endsWith(".pdf") then Right(pdfText(bytes))
        else if name.endsWith(".rtf") then Right(rtfText(bytes))
        else Right(new String(bytes, StandardCharsets.UTF_8))
      catch case _: Throwable => Left("Failed to read :no_entry:")

  private def pdfText(bytes: Array[Byte]): String =
    val document = Loader.loadPDF(bytes)
    try PDFTextStripper().getText(document)
    finally document.close()

  private def rtfText(bytes: Array[Byte]): String =
    val kit = RTFEditorKit()
    val document = kit.createDefaultDocument()
    kit.read(ByteArrayInputStream(bytes), document, 0)
    document.getText(0, document.getLength)

  private def summarize(
      event: SlashCommandInteractionEvent,
      apiKey: String,
      accountId: String,
      inputText: String
  ): Unit =
    CloudflareAi.summarize(apiKey, accountId, inputText) match
      case CloudflareAi.ChatResult.Fail(detail) =>
        event.getHook.editOriginalEmbeds(red(s"Summarization failed :no_entry:\n$detail")).queue()
      case CloudflareAi.ChatResult.Ok(summary) =>
        val embed = EmbedBuilder()
          .setTitle("Summary")
          .setDescription(if summary.nonEmpty then summary else "e")
          .setColor(ExerinityCorpus.Accent)
          .setFooter("used gpt-oss-120b")
          .build()
        event.getHook.editOriginalEmbeds(embed).queue()

  private def red(text: String) = EmbedBuilder().setColor(Color.RED).setDescription(text).build()
