package com.exerinity.ex3.commands.music

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.corpus.GuardCorpus.with_key
import com.exerinity.ex3.corpus.OptionCorpus.flag
import com.exerinity.ex3.corpus.ReplyCorpus.{defer, deny}
import com.exerinity.ex3.services.{HttpJson, Json, UrlCodec}
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}
import net.dv8tion.jda.api.utils.data.DataObject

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
    with_key(event, ctx.config.lastfmApiKey, "Last.fm API key") { key =>
      val user = event.getOption("username").getAsString
      val show2 = flag(event, "only_latest")
      val show3 = flag(event, "only_list")
      if show2 && show3 then deny(event, "You cannot use both options at the same time!")
      else
        defer(event, ctx, "Failed to load :no_entry:")(
          lookup(event, user, UrlCodec.encode(user), key, show2, show3)
        )
    }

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
      event.getHook.editOriginal(s"Error: ${uinf.getString("message", "")}").queue()
    else
      val rin = DataObject.fromJson(
        HttpJson
          .get(
            s"https://ws.audioscrobbler.com/2.0/?method=user.getRecentTracks&user=$enc&api_key=$key&limit=5&format=json"
          )
          .body()
      )
      val usr = uinf.getObject("user")
      val tracks = Json.opt_object(rin, "recenttracks").map(Json.objects(_, "track")).getOrElse(Seq.empty)
      val embed1 = buildListEmbed(usr, tracks)
      val embed2 = buildLatestEmbed(usr, tracks)
      if !show2 && !show3 then event.getHook.editOriginalEmbeds(embed1, embed2.build()).queue()
      else if show2 then
        embed2.setTitle(usr.getString("name", user)).setUrl(usr.getString("url", ""))
        event.getHook.editOriginalEmbeds(embed2.build()).queue()
      else event.getHook.editOriginalEmbeds(embed1).queue()

  private def buildListEmbed(usr: DataObject, tracks: Seq[DataObject]): net.dv8tion.jda.api.entities.MessageEmbed =
    val desc =
      if tracks.isEmpty then "No recent scrobbles found"
      else
        tracks.map { track =>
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
      .setThumbnail(imageUrl(usr, "large").orNull)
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

  private def buildLatestEmbed(usr: DataObject, tracks: Seq[DataObject]): EmbedBuilder =
    val embed = EmbedBuilder().setColor(ExerinityCorpus.Accent)
    tracks.headOption match
      case None => embed.setDescription("No recent activity")
      case Some(latest) =>
        val artist = latest.getObject("artist").getString("#text", "unknown artist")
        val album = latest.getObject("album").getString("#text", "not sure lol")
        val when = if latest.isNull("date") then "Now playing" else latest.getObject("date").getString("#text", "")
        embed.setAuthor(when)
        embed.setDescription(
          s"**[${latest.getString("name", "")}](${latest.getString("url", "#")})** by **$artist** from the album **$album**\n"
        )
        embed.setThumbnail(imageUrl(latest, "extralarge").orNull)
    embed

  private def imageUrl(o: DataObject, size: String): Option[String] =
    Json.objects(o, "image").find(_.getString("size", "") == size).flatMap(Json.opt_string(_, "#text"))
