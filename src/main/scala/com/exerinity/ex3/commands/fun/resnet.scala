package com.exerinity.ex3.commands.`fun`

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.corpus.GuardCorpus.with_cloudflare
import com.exerinity.ex3.corpus.ReplyCorpus.{defer, fail}
import com.exerinity.ex3.services.{HttpJson, Json}
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}

object ResnetCommand extends SlashCommand:

  def name: String = "resnet"

  private val validTypes = Set(
    "image/png",
    "image/jpeg",
    "image/jpg",
    "image/webp",
    "image/gif",
    "image/bmp",
    "image/tiff",
    "image/svg+xml",
    "image/heic",
    "image/heif"
  )

  def data =
    Commands
      .slash(name, "🟨 FUN: get a list of objects in an image")
      .addOptions(OptionData(OptionType.ATTACHMENT, "image", "the image file to classify", true))

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    with_cloudflare(event, ctx) { (apiKey, accountId) =>
      defer(event, ctx, "Image classification failed :no_entry:")(classify(event, apiKey, accountId))
    }

  private def classify(event: SlashCommandInteractionEvent, apiKey: String, accountId: String): Unit =
    val start = System.currentTimeMillis()
    val file = event.getOption("image").getAsAttachment
    val ctype = Option(file.getContentType).getOrElse("")
    if !validTypes.contains(ctype) then fail(event, "Invalid image type :no_entry:")
    else if file.getSize > 3 * 1024 * 1024 then fail(event, "Image size exceeds 3MB limit :no_entry:")
    else
      val bytes = HttpJson.getBytes(file.getUrl).body()
      val url =
        s"https://api.cloudflare.com/client/v4/accounts/$accountId/ai/run/@cf/microsoft/resnet-50"
      val resp = HttpJson.postBytes(url, bytes, Map("Authorization" -> s"Bearer $apiKey"))
      val data = net.dv8tion.jda.api.utils.data.DataObject.fromJson(resp.body())
      if resp.statusCode() >= 300 || !data.getBoolean("success", false) then throw new RuntimeException("fail")
      val classifications = Json.objects(data.getArray("result")).take(10).map { item =>
        (item.getString("label", ""), item.getDouble("score", 0.0) * 100.0)
      }
      val elapsed = System.currentTimeMillis() - start
      val desc =
        if classifications.isEmpty then "No classifications found"
        else classifications.map { case (l, s) => s"**$l**\n-# confidence: ${f"$s%.2f"}%" }.mkString("\n")
      val embed = EmbedBuilder()
        .setAuthor(s"found ${classifications.length} classifications", null, null)
        .setDescription(desc)
        .setColor(ExerinityCorpus.Accent)
        .setImage(file.getUrl)
        .setFooter(s"took $elapsed ms")
        .build()
      event.getHook.editOriginalEmbeds(embed).queue()
