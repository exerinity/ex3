package com.exerinity.ex3.commands.music

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.services.HttpJson
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}
import net.dv8tion.jda.api.utils.data.{DataArray, DataObject}

import java.awt.Color
import java.net.URLEncoder
import java.nio.charset.StandardCharsets

object LyricsCommand extends SlashCommand:

  private val UserAgent = "ex3-by-exerinity: bot.exerinity.com"
  private val DefaultCover =
    "https://cdn.discordapp.com/attachments/1100988859306260510/1100988859306260510/cover.png"

  def name: String = "lyrics"

  def data =
    Commands
      .slash(name, "🟦 MUSIC: get lyrics for a song")
      .addOptions(OptionData(OptionType.STRING, "query", "query to search for lyrics", true))

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    val query = event.getOption("query").getAsString
    event.deferReply().queue(
      _ =>
        try
          val encQ = URLEncoder.encode(query, StandardCharsets.UTF_8)
          val search =
            DataArray.fromJson(
              HttpJson
                .get(s"https://lrclib.net/api/search?q=$encQ", headers = Map("User-Agent" -> UserAgent))
                .body()
            )
          if search == null || search.isEmpty then
            event.getHook.editOriginalEmbeds(red("No results :no_entry:")).queue()
          else
            val track = search.getObject(0)
            val trackName = track.getString("trackName", "")
            val artistName = track.getString("artistName", "")
            val albumName = track.getString("albumName", "")
            val duration = track.getLong("duration", 0L)
            val lyricsUrl =
              s"https://lrclib.net/api/get?track_name=${URLEncoder.encode(trackName, StandardCharsets.UTF_8)}&artist_name=${URLEncoder.encode(artistName, StandardCharsets.UTF_8)}&album_name=${URLEncoder.encode(albumName, StandardCharsets.UTF_8)}&duration=$duration"
            val lyricsData =
              DataObject.fromJson(HttpJson.get(lyricsUrl, headers = Map("User-Agent" -> UserAgent)).body())
            if lyricsData.getBoolean("instrumental", false) then
              event.getHook.editOriginalEmbeds(info("The song is an instrumental")).queue()
            else if lyricsData.getInt("status", 200) == 404 || lyricsData.isNull("plainLyrics") then
              event.getHook.editOriginal("No lyrics found for this song!").queue()
            else
              var cover = DefaultCover
              val mbQ =
                s"""artist:"${artistName.replace("\"", "\\\"")}" AND recording:"${trackName.replace("\"", "\\\"")}""""
              try
                val mb =
                  DataObject.fromJson(
                    HttpJson
                      .get(
                        s"https://musicbrainz.org/ws/2/recording?query=${URLEncoder.encode(mbQ, StandardCharsets.UTF_8)}&fmt=json",
                        headers = Map("User-Agent" -> UserAgent)
                      )
                      .body()
                  )
                val recordings = mb.getArray("recordings")
                if recordings != null && !recordings.isEmpty then
                  val releases = recordings.getObject(0).getArray("releases")
                  if releases != null && !releases.isEmpty then
                    val releaseId = releases.getObject(0).getString("id")
                    cover = s"https://coverartarchive.org/release/$releaseId/front"
              catch case _: Throwable => ()
              val plain = lyricsData.getString("plainLyrics", "")
              val desc = if plain.length > 2048 then plain.take(2045) + "..." else plain
              val embed = EmbedBuilder()
                .setColor(ExerinityCorpus.Accent)
                .setAuthor(artistName, null, null)
                .setThumbnail(cover)
                .setTitle(trackName)
                .setDescription(desc)
                .setFooter("Provided by LRCLIB.net, cover art (if any) from Cover Art Archive")
                .build()
              event.getHook.editOriginalEmbeds(embed).queue()
        catch
          case _: Throwable => event.getHook.editOriginalEmbeds(red("Failed to get lyrics :no_entry:")).queue()
      ,
      _.printStackTrace()
    )

  private def red(text: String) = EmbedBuilder().setColor(Color.RED).setDescription(text).build()
  private def info(text: String) = EmbedBuilder().setColor(Color.BLUE).setDescription(text).build()
