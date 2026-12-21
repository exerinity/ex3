package com.exerinity.ex3.commands.media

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
import java.net.URLEncoder
import java.nio.charset.StandardCharsets

object IncompetechCommand extends SlashCommand:

  def name: String = "incompetech"

  def data =
    Commands
      .slash(name, "🟪 MEDIA: get info on a Kevin MacLeod song")
      .addOptions(OptionData(OptionType.STRING, "song", "the title of the song", true))

  private val cacheLifetimeMs = 6 * 60 * 60 * 1000L
  @volatile private var cachedPieces: Option[(DataArray, Long)] = None

  private def pieces(): DataArray =
    cachedPieces.filter((_, at) => System.currentTimeMillis() - at < cacheLifetimeMs) match
      case Some((arr, _)) => arr
      case None =>
        val arr = DataArray.fromJson(HttpJson.get("https://incompetech.com/music/royalty-free/pieces.json").body())
        cachedPieces = Some((arr, System.currentTimeMillis()))
        arr

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    event.deferReply().queue(
      _ =>
        try run(event)
        catch
          case _: Throwable =>
            event.getHook
              .editOriginalEmbeds(EmbedBuilder().setColor(Color.RED).setDescription("Failed to search songs :no_entry:").build())
              .queue()
      ,
      _.printStackTrace()
    )

  private def run(event: SlashCommandInteractionEvent): Unit =
    val song = event.getOption("song").getAsString
    val arr = pieces()
    val matchItem = (0 until arr.length()).view
      .map(i => arr.getObject(i))
      .find(o => o.getString("title", "").equalsIgnoreCase(song))
    matchItem match
      case None =>
        event.getHook
          .editOriginalEmbeds(
            EmbedBuilder().setColor(Color.RED).setDescription(s"Could not find the song **$song** :x:").build()
          )
          .queue()
      case Some(res) =>
        val embed = EmbedBuilder()
          .setColor(ExerinityCorpus.Accent)
          .setTitle(res.getString("title", song))
          .setDescription(res.getString("description", ""))
        val filename = res.getString("filename", "")
        embed.addField(
          "Play",
          s"[Click here](https://incompetech.com/music/royalty-free/mp3-royaltyfree/${URLEncoder.encode(filename, StandardCharsets.UTF_8)})",
          false
        )
        addIf(embed, "Instruments", res.getString("instruments", ""))
        addIf(embed, "Genre", res.getString("genre", ""))
        addIf(embed, "BPM", res.getString("bpm", ""))
        addIf(embed, "Length", res.getString("length", ""))
        addIf(embed, "Feel", res.getString("feel", ""))
        addIf(embed, "Uploaded", res.getString("uploaded", ""))
        addIf(embed, "ISRC", res.getString("isrc", ""))
        addIf(embed, "Collection", res.getString("collection", ""))
        addIf(embed, "Sheet music", res.getString("sheetmusic", ""))
        addIf(embed, "Video", res.getString("video", ""))
        addIf(embed, "iTunes", res.getString("itunes", ""))
        addIf(embed, "WAV", res.getString("wav", ""))
        addIf(embed, "Film music URL", res.getString("filmmusicURL", ""))
        event.getHook.editOriginalEmbeds(embed.build()).queue()

  private def addIf(embed: EmbedBuilder, name: String, value: String): Unit =
    Option(value).filter(_.nonEmpty).foreach(v => embed.addField(name, v, false))
