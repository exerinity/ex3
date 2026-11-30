package com.exerinity.ex3.commands.`fun`

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.services.HttpJson
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}
import net.dv8tion.jda.api.utils.data.DataArray

import java.awt.Color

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
    (ctx.config.cloudflareApiKey, ctx.config.cloudflareAccountId) match
      case (None, _) | (_, None) =>
        event.replyEmbeds(red("Cloudflare credentials are not configured :x:")).queue()
      case (Some(apiKey), Some(accountId)) =>
        event.deferReply().queue(
          _ =>
            val start = System.currentTimeMillis()
            val file = event.getOption("image").getAsAttachment
            val ctype = Option(file.getContentType).getOrElse("")
            if !validTypes.contains(ctype) then
              event.getHook.editOriginalEmbeds(red("Invalid image type :no_entry:")).queue()
            else if file.getSize > 3 * 1024 * 1024 then
              event.getHook.editOriginalEmbeds(red("Image size exceeds 3MB limit :no_entry:")).queue()
            else
              try
                val bytes = HttpJson.getBytes(file.getUrl).body()
                val url =
                  s"https://api.cloudflare.com/client/v4/accounts/$accountId/ai/run/@cf/microsoft/resnet-50"
                val resp = HttpJson.postBytes(url, bytes, Map("Authorization" -> s"Bearer $apiKey"))
                val data = net.dv8tion.jda.api.utils.data.DataObject.fromJson(resp.body())
                if resp.statusCode() >= 300 || !data.getBoolean("success", false) then throw new RuntimeException("fail")
                val result = data.getArray("result")
                val classifications = (0 until Math.min(10, result.length())).map { i =>
                  val item = result.getObject(i)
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
              catch
                case _: Throwable =>
                  event.getHook.editOriginalEmbeds(red("Image classification failed :no_entry:")).queue()
          ,
          _.printStackTrace()
        )

  private def red(text: String) = EmbedBuilder().setColor(Color.RED).setDescription(text).build()
