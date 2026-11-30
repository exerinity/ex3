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

import java.awt.Color
import java.nio.file.{Files, Path}
import scala.util.Random

object MakeItABannerCommand extends SlashCommand:

  def name: String = "make-it-a-banner"

  def data =
    Commands
      .slash(name, "🟪 MEDIA: forcibly stretch any image into a 1500x500 banner")
      .addOptions(
        OptionData(OptionType.ATTACHMENT, "image", "upload an image file (png, jpg, jpeg, webp, gif)", true)
      )

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    event.deferReply().queue(
      _ =>
        val attachment = event.getOption("image").getAsAttachment
        val contentType = Option(attachment.getContentType).getOrElse("")
        if !contentType.startsWith("image/") then
          event.getHook.editOriginalEmbeds(red("Invalid image type :no_entry:")).queue()
        else
          val inputPath = Path.of(s"temp_input_${event.getId}")
          val outputPath = Path.of(s"temp_output_${event.getId}.png")
          try
            val bytes = HttpJson.getBytes(attachment.getUrl).body()
            Files.write(inputPath, bytes)
            val workInput =
              if contentType == "image/gif" then extractGifFirstFrame(inputPath)
              else inputPath
            runFfmpeg(workInput, outputPath)
            val random = Random.alphanumeric.take(6).mkString
            val upload = FileUpload.fromData(outputPath.toFile, s"$random.png")
            val embed =
              EmbedBuilder().setColor(ExerinityCorpus.Accent).setDescription("Here you go:").setImage(s"attachment://$random.png").build()
            event.getHook.editOriginalEmbeds(embed).setFiles(upload).queue()
          catch
            case _: Throwable =>
              event.getHook.editOriginalEmbeds(red("An error occurred :x:")).queue()
          finally
            cleanup(inputPath)
            cleanup(outputPath)
            cleanup(Path.of(inputPath.toString + "_frame.png"))
      ,
      _.printStackTrace()
    )

  private def extractGifFirstFrame(gifPath: Path): Path =
    val frame = Path.of(gifPath.toString + "_frame.png")
    runFfmpegArgs(Seq("-y", "-i", gifPath.toString, "-vframes", "1", frame.toString))
    frame

  private def runFfmpeg(input: Path, output: Path): Unit =
    runFfmpegArgs(Seq("-y", "-i", input.toString, "-vf", "scale=1500:500", output.toString))

  private def runFfmpegArgs(args: Seq[String]): Unit =
    val pb = new ProcessBuilder((Seq("ffmpeg") ++ args)*)
    pb.inheritIO()
    val code = pb.start().waitFor()
    if code != 0 then throw new RuntimeException("ffmpeg failed")

  private def cleanup(path: Path): Unit =
    try Files.deleteIfExists(path)
    catch case _: Throwable => ()

  private def red(text: String) = EmbedBuilder().setColor(Color.RED).setDescription(text).build()
