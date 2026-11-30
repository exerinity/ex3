package com.exerinity.ex3.commands.`fun`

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
import java.nio.charset.StandardCharsets
import java.util.{Base64, UUID}

object AiGenCommand extends SlashCommand:

  def name: String = "ai-img"

  private final case class ImageModel(id: String, label: String, multipart: Boolean = false)

  private val models: Map[String, ImageModel] = Map(
    "flux-2-klein-9b"               -> ImageModel("@cf/black-forest-labs/flux-2-klein-9b", "FLUX.2 [klein] 9B", multipart = true),
    "flux-2-klein-4b"               -> ImageModel("@cf/black-forest-labs/flux-2-klein-4b", "FLUX.2 [klein] 4B", multipart = true),
    "flux-2-dev"                    -> ImageModel("@cf/black-forest-labs/flux-2-dev", "FLUX.2 [dev]", multipart = true),
    "lucid-origin"                  -> ImageModel("@cf/leonardo/lucid-origin", "Lucid Origin"),
    "phoenix-1.0"                   -> ImageModel("@cf/leonardo/phoenix-1.0", "Phoenix 1.0"),
    "flux-1-schnell"                -> ImageModel("@cf/black-forest-labs/flux-1-schnell", "FLUX.1 [schnell]"),
    "stable-diffusion-xl-lightning" -> ImageModel("@cf/bytedance/stable-diffusion-xl-lightning", "Stable Diffusion XL Lightning"),
    "dreamshaper-8-lcm"             -> ImageModel("@cf/lykon/dreamshaper-8-lcm", "DreamShaper 8 LCM"),
    "stable-diffusion-v1-5-img2img"  -> ImageModel("@cf/runwayml/stable-diffusion-v1-5-img2img", "Stable Diffusion v1.5 (img2img)"),
    "stable-diffusion-v1-5-inpainting" -> ImageModel(
      "@cf/runwayml/stable-diffusion-v1-5-inpainting",
      "Stable Diffusion v1.5 (inpainting)"
    ),
    "stable-diffusion-xl-base-1.0"  -> ImageModel("@cf/stabilityai/stable-diffusion-xl-base-1.0", "Stable Diffusion XL Base 1.0")
  )

  def data =
    val modelOption = OptionData(OptionType.STRING, "model", "which model to use", true)
    models.foreach { case (key, m) => modelOption.addChoice(m.label, key) }
    Commands
      .slash(name, "🟨 FUN: generate an AI image from a text prompt")
      .addOptions(
        OptionData(OptionType.STRING, "prompt", "what to generate", true),
        modelOption
      )

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    (ctx.config.cloudflareApiKey, ctx.config.cloudflareAccountId) match
      case (None, _) | (_, None) =>
        event.replyEmbeds(red("Cloudflare credentials are not configured :x:")).queue()
      case (Some(apiKey), Some(accountId)) =>
        val prompt = event.getOption("prompt").getAsString
        val modelKey = event.getOption("model").getAsString
        models.get(modelKey) match
          case None =>
            event.replyEmbeds(red("Unknown model :no_entry:")).queue()
          case Some(model) =>
            event.deferReply().queue(
              _ => generate(event, apiKey, accountId, prompt, model),
              _.printStackTrace()
            )

  private def generate(
      event: SlashCommandInteractionEvent,
      apiKey: String,
      accountId: String,
      prompt: String,
      model: ImageModel
  ): Unit =
    val startedAt = System.currentTimeMillis()
    val url = s"https://api.cloudflare.com/client/v4/accounts/$accountId/ai/run/${model.id}"
    val auth = Map("Authorization" -> s"Bearer $apiKey")
    try
      val resp =
        if model.multipart then
          val (boundary, body) = multipartPromptBody(prompt)
          HttpJson.postMultipart(url, boundary, body, headers = auth, timeoutSeconds = 180)
        else
          HttpJson.postJsonWithResponse(
            url,
            DataObject.empty().put("prompt", prompt).toString,
            headers = auth,
            timeoutSeconds = 180
          )
      parseImageBytes(resp.statusCode(), resp.body()) match
        case Left(detail) =>
          failHook(event, detail)
        case Right(bytes) =>
          val elapsed = System.currentTimeMillis() - startedAt
          val embed = EmbedBuilder()
            .setColor(ExerinityCorpus.Accent)
            .setDescription(truncate(prompt, 400))
            .setImage("attachment://img.png")
            .setFooter(s"took ${elapsed}ms - ${model.label}")
            .build()
          event.getHook.editOriginalEmbeds(embed).setFiles(FileUpload.fromData(bytes, "img.png")).queue()
    catch
      case err: Throwable =>
        val message = Option(err.getMessage).getOrElse(err.toString)
        failHook(event, message)

  private def parseImageBytes(status: Int, body: String): Either[String, Array[Byte]] =
    if body == null || body.isEmpty then
      if status >= 300 then Left(s"HTTP $status :no_entry:")
      else Left("Empty response from engine :no_entry:")
    else
      try
        val root = DataObject.fromJson(body)
        if status >= 300 || !root.getBoolean("success", false) then Left(apiError(status, root))
        else
          val result = if root.isNull("result") then null else root.getObject("result")
          if result != null && !result.isNull("image") then
            val b64 = result.getString("image", "")
            if b64.isEmpty then Left("Engine returned empty image :no_entry:")
            else Right(Base64.getDecoder.decode(b64))
          else Left("Unexpected AI response shape :no_entry:")
      catch
        case _: Throwable =>
          if status >= 300 then Left(s"HTTP $status :no_entry:")
          else Left("Unexpected AI response shape :no_entry:")

  private def apiError(status: Int, root: DataObject): String =
    val errors = if root.isNull("errors") then null else root.getArray("errors")
    if errors != null && !errors.isEmpty then
      val msgs = (0 until errors.length()).map { i =>
        errors.getObject(i).getString("message", "error")
      }
      s"API error (${status}): ${msgs.mkString("; ")}"
    else if status >= 300 then s"HTTP $status :no_entry:"
    else "Image generation failed :no_entry:"

  private def multipartPromptBody(prompt: String): (String, Array[Byte]) =
    val boundary = s"----ex3${UUID.randomUUID().toString.replace("-", "")}"
    val body =
      s"--$boundary\r\nContent-Disposition: form-data; name=\"prompt\"\r\n\r\n$prompt\r\n--$boundary--\r\n"
    (boundary, body.getBytes(StandardCharsets.UTF_8))

  private def truncate(text: String, max: Int): String =
    if text.length > max then s"${text.take(max)}..." else text

  private def failHook(event: SlashCommandInteractionEvent, message: String): Unit =
    val clipped = message.take(1900)
    event.getHook
      .editOriginal(
        s"Image generation failed :no_entry:\n```\n$clipped\n```"
      )
      .queue()

  private def red(text: String) = EmbedBuilder().setColor(Color.RED).setDescription(text).build()
