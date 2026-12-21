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

object LastfmCommand extends SlashCommand:

  def name: String = "lastfm"

  def data =
    Commands
      .slash(name, "🟦 MUSIC: get info on a Last.fm user")
      .addOptions(
        OptionData(OptionType.STRING, "username", "the username", true),
        OptionData(OptionType.BOOLEAN, "only_latest", "show only now playing or latest song"),
        OptionData(OptionType.BOOLEAN, "only_list", "show only the list of recent scrobbles")
      )

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    ctx.config.lastfmApiKey match
      case None =>
        event.replyEmbeds(red("Last.fm API key is not configured :x:")).queue()
      case Some(key) =>
        val user = event.getOption("username").getAsString
        val show2 = Option(event.getOption("only_latest")).exists(_.getAsBoolean)
        val show3 = Option(event.getOption("only_list")).exists(_.getAsBoolean)
        if show2 && show3 then
          event
            .replyEmbeds(red("You cannot use both options at the same time!"))
            .queue()
        else
          val enc = URLEncoder.encode(user, StandardCharsets.UTF_8)
          event.deferReply().queue(
            _ =>
              try lookup(event, user, enc, key, show2, show3)
              catch case _: Throwable => event.getHook.editOriginalEmbeds(red("Failed to load :no_entry:")).queue()
            ,
            _.printStackTrace()
          )

  private def lookup(
      event: SlashCommandInteractionEvent,
      user: String,
      enc: String,
      key: String,
      show2: Boolean,
      show3: Boolean
  ): Unit =
    val uinf =
      DataObject.fromJson(
        HttpJson
          .get(
            s"https://ws.audioscrobbler.com/2.0/?method=user.getInfo&user=$enc&api_key=$key&format=json"
          )
          .body()
      )
    if !uinf.isNull("error") then
      event.getHook.editOriginal(s"Error: ${uinf.getObject("error").getString("message", "")}").queue()
    else
      val rin = DataObject.fromJson(
        HttpJson
          .get(
            s"https://ws.audioscrobbler.com/2.0/?method=user.getRecentTracks&user=$enc&api_key=$key&limit=5&format=json"
          )
          .body()
      )
      val usr = uinf.getObject("user")
      val tracks = rin.getObject("recenttracks").getArray("track")
      val embed1 = buildListEmbed(usr, tracks)
      val embed2 = buildLatestEmbed(usr, tracks)
      if !show2 && !show3 then event.getHook.editOriginalEmbeds(embed1, embed2.build()).queue()
      else if show2 then
        embed2.setTitle(usr.getString("name", user)).setUrl(usr.getString("url", ""))
        event.getHook.editOriginalEmbeds(embed2.build()).queue()
      else event.getHook.editOriginalEmbeds(embed1).queue()

  private def buildListEmbed(usr: DataObject, tracks: DataArray): net.dv8tion.jda.api.entities.MessageEmbed =
    val thumb =
      imageUrl(usr.getArray("image"), "large")
    val desc =
      if tracks == null || tracks.isEmpty then "No recent scrobbles found"
      else
        (0 until tracks.length()).map { i =>
          val track = tracks.getObject(i)
          val artist = track.getObject("artist").getString("#text", "Unknown Artist")
          val song = track.getString("name", "Unknown Song")
          val time = if track.isNull("date") then "Now playing" else track.getObject("date").getString("#text", "")
          val trackUrl = track.getString("url", "#")
          s"**[$song]($trackUrl)** by **[${artist}](https://www.last.fm/music/${artist.replace(' ', '+')})**\n$time\n"
        }.mkString("\n")
    val embed = EmbedBuilder()
      .setColor(ExerinityCorpus.Accent)
      .setTitle(usr.getString("name", ""))
      .setUrl(usr.getString("url", ""))
      .setThumbnail(Option(thumb).filter(_.nonEmpty).orNull)
    embed.addField("Scrobbles", usr.getString("playcount", "N/A"), true)
    embed.addField("Tracks", usr.getString("track_count", "N/A"), true)
    embed.addField("Albums", usr.getString("album_count", "N/A"), true)
    embed.addField("Artists", usr.getString("artist_count", "N/A"), true)
    val country = usr.getString("country", "")
    embed.addField("Country", if country != "None" then country else "Unknown", true)
    val gender = usr.getString("gender", "")
    embed.addField("Gender", if gender != "n" then gender else "Not Specified", true)
    val unix = usr.getObject("registered").getLong("unixtime", 0L)
    embed.addField("Joined", s"<t:$unix>, <t:$unix:R>", true)
    embed.setDescription(desc)
    embed.build()

  private def buildLatestEmbed(usr: DataObject, tracks: DataArray): EmbedBuilder =
    val latest = if tracks != null && tracks.length() > 0 then tracks.getObject(0) else null
    val embed = EmbedBuilder().setColor(ExerinityCorpus.Accent)
    if latest == null then embed.setDescription("No recent activity")
    else
      val artist = latest.getObject("artist").getString("#text", "unknown artist")
      val album = latest.getObject("album").getString("#text", "not sure lol")
      val when = if latest.isNull("date") then "Now playing" else latest.getObject("date").getString("#text", "")
      embed.setAuthor(when)
      embed.setDescription(
        s"**[${latest.getString("name", "")}](${latest.getString("url", "#")})** by **$artist** from the album **$album**\n"
      )
      embed.setThumbnail(Option(imageUrl(latest.getArray("image"), "extralarge")).filter(_.nonEmpty).orNull)
    embed

  private def imageUrl(images: DataArray, size: String): String =
    if images == null then ""
    else
      var i = 0
      var found = ""
      while i < images.length() do
        val o = images.getObject(i)
        if o.getString("size", "") == size then found = o.getString("#text", "")
        i += 1
      found

  private def red(text: String) = EmbedBuilder().setColor(Color.RED).setDescription(text).build()
