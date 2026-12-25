package com.exerinity.ex3.commands.music

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.{ExerinityCorpus, LinkCorpus}
import com.exerinity.ex3.corpus.ReplyCorpus.{defer, no_results}
import com.exerinity.ex3.corpus.TextCorpus.clip
import com.exerinity.ex3.services.{HttpJson, UrlCodec}
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}
import net.dv8tion.jda.api.utils.data.{DataArray, DataObject}

import java.awt.Color

object LyricsCommand extends SlashCommand:

  private val headers = Map("User-Agent" -> LinkCorpus.UserAgent)
  private val DefaultCover =
    "https://cdn.discordapp.com/attachments/1100988859306260510/1100988859306260510/cover.png"

  def name: String = "lyrics"

  def data =
    Commands
      .slash(name, "🟦 MUSIC: get lyrics for a song")
      .addOptions(OptionData(OptionType.STRING, "query", "query to search for lyrics", true))

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    defer(event, ctx, "Failed to get lyrics :no_entry:")(lookup(event))

  private def lookup(event: SlashCommandInteractionEvent): Unit =
    val encQ = UrlCodec.encode(event.getOption("query").getAsString)
    val search =
      DataArray.fromJson(HttpJson.get(s"https://lrclib.net/api/search?q=$encQ", headers = headers).body())
    if search == null || search.isEmpty then no_results(event)
    else
      val track = search.getObject(0)
      val trackName = track.getString("trackName", "")
      val artistName = track.getString("artistName", "")
      val albumName = track.getString("albumName", "")
      val duration = track.getLong("duration", 0L)
      val lyricsUrl =
        s"https://lrclib.net/api/get?track_name=${UrlCodec.encode(trackName)}&artist_name=${UrlCodec.encode(artistName)}&album_name=${UrlCodec.encode(albumName)}&duration=$duration"
      val lyricsData = DataObject.fromJson(HttpJson.get(lyricsUrl, headers = headers).body())
      if lyricsData.getBoolean("instrumental", false) then
        event.getHook.editOriginalEmbeds(info("The song is an instrumental")).queue()
      else if lyricsData.getInt("status", 200) == 404 || lyricsData.isNull("plainLyrics") then
        event.getHook.editOriginal("No lyrics found for this song!").queue()
      else
        val embed = EmbedBuilder()
          .setColor(ExerinityCorpus.Accent)
          .setAuthor(artistName, null, null)
          .setThumbnail(coverUrl(artistName, trackName))
          .setTitle(trackName)
          .setDescription(clip(lyricsData.getString("plainLyrics", ""), 2048))
          .setFooter("Provided by LRCLIB.net, cover art (if any) from Cover Art Archive")
          .build()
        event.getHook.editOriginalEmbeds(embed).queue()

  private def coverUrl(artistName: String, trackName: String): String =
    val mbQ =
      s"""artist:"${artistName.replace("\"", "\\\"")}" AND recording:"${trackName.replace("\"", "\\\"")}""""
    try
      val mb =
        DataObject.fromJson(
          HttpJson
            .get(
              s"https://musicbrainz.org/ws/2/recording?query=${UrlCodec.encode(mbQ)}&fmt=json",
              headers = headers
            )
            .body()
        )
      val releaseId = mb.getArray("recordings").getObject(0).getArray("releases").getObject(0).getString("id")
      s"https://coverartarchive.org/release/$releaseId/front"
    catch case _: Throwable => DefaultCover

  private def info(text: String) = EmbedBuilder().setColor(Color.BLUE).setDescription(text).build()
