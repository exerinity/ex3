package com.exerinity.ex3.commands.music

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.corpus.GuardCorpus.with_credentials
import com.exerinity.ex3.corpus.ReplyCorpus.{NoResults, defer, fail, no_results}
import com.exerinity.ex3.services.{HttpJson, Json, TimedCache, UrlCodec}
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData, SubcommandData}
import net.dv8tion.jda.api.interactions.components.ActionRow
import net.dv8tion.jda.api.interactions.components.buttons.Button
import net.dv8tion.jda.api.utils.data.{DataArray, DataObject}

import java.nio.charset.StandardCharsets
import java.util.Base64

object SpotifyCommand extends SlashCommand:

  def name: String = "spotify"

  def data =
    Commands
      .slash(name, "🟦 MUSIC: search Spotify")
      .addSubcommands(
        new SubcommandData("track", "🟦 MUSIC: search for a track").addOptions(
          OptionData(OptionType.STRING, "query", "track name or artist", true)
        ),
        new SubcommandData("podcast", "🟦 MUSIC: search for a podcast").addOptions(
          OptionData(OptionType.STRING, "query", "podcast name or host", true)
        ),
        new SubcommandData("playlist", "🟦 MUSIC: search for a playlist").addOptions(
          OptionData(OptionType.STRING, "query", "playlist name", true)
        ),
        new SubcommandData("artist", "🟦 MUSIC: get artist info").addOptions(
          OptionData(OptionType.STRING, "name", "artist name", true)
        ),
        new SubcommandData("album", "🟦 MUSIC: get album details").addOptions(
          OptionData(OptionType.STRING, "name", "album name or artist", true)
        )
      )

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    with_credentials(event, ctx.config.spotifyClientId, ctx.config.spotifyClientSecret, "Spotify") { (id, secret) =>
      defer(event, ctx, NoResults) {
        accessToken(id, secret) match
          case None => fail(event, "Spotify auth failed :x:")
          case Some(token) =>
            event.getSubcommandName match
              case "track"    => track(event, token)
              case "podcast"  => podcast(event, token)
              case "playlist" => playlist(event, token)
              case "artist"   => artist(event, token)
              case "album"    => album(event, token)
              case _          => ()
      }
    }

  private val cachedToken = TimedCache[String]()

  private def accessToken(id: String, secret: String): Option[String] =
    cachedToken.get_or_load {
      val basic = Base64.getEncoder.encodeToString(s"$id:$secret".getBytes(StandardCharsets.UTF_8))
      val resp = HttpJson.postForm(
        "https://accounts.spotify.com/api/token",
        "grant_type=client_credentials",
        headers = Map("Authorization" -> s"Basic $basic")
      )
      if resp.statusCode() >= 300 then None
      else
        val data = DataObject.fromJson(resp.body())
        Json.opt_string(data, "access_token").map((_, (data.getLong("expires_in", 3600L) - 60L) * 1000L))
    }

  private def auth(token: String): Map[String, String] = Map("Authorization" -> s"Bearer $token")

  private def track(event: SlashCommandInteractionEvent, token: String): Unit =
    searchOne(event, token, "track", event.getOption("query").getAsString) { track =>
      val url = track.getObject("external_urls").getString("spotify")
      val album = track.getObject("album")
      val thumb = imageUrl(album)
      val artists = stringList(track.getArray("artists"), "name").mkString(", ")
      val embed = EmbedBuilder()
        .setColor(ExerinityCorpus.Accent)
        .setAuthor(track.getString("name"), null, null)
        .setThumbnail(thumb.orNull)
        .addField("Artist", artists, true)
        .addField("Album", album.getString("name"), true)
        .addField("Duration", durate(track.getInt("duration_ms", 0)), true)
        .setFooter("Open in Spotify:")
        .setDescription(s"[Listen on Spotify]($url)")
        .build()
      val row = ActionRow.of(Button.link(url, "Spotify"))
      event.getHook.editOriginalEmbeds(embed).setComponents(row).queue()
    }

  private def podcast(event: SlashCommandInteractionEvent, token: String): Unit =
    searchOne(event, token, "show", event.getOption("query").getAsString) { show =>
      val url = show.getObject("external_urls").getString("spotify")
      val desc = Json.opt_string(show, "description").map(_.take(200) + "...").getOrElse("")
      val embed = EmbedBuilder()
        .setColor(ExerinityCorpus.Accent)
        .setAuthor(show.getString("name"), null, null)
        .setThumbnail(imageUrl(show).orNull)
        .addField("Publisher", show.getString("publisher", "N/A"), true)
        .addField("Episodes", show.getInt("total_episodes", 0).toString, true)
        .setFooter("Open in Spotify:")
        .setDescription(s"$desc\n\n[Listen on Spotify]($url)")
        .build()
      event.getHook.editOriginalEmbeds(embed).setComponents(ActionRow.of(Button.link(url, "Spotify"))).queue()
    }

  private def playlist(event: SlashCommandInteractionEvent, token: String): Unit =
    searchOne(event, token, "playlist", event.getOption("query").getAsString) { playlist =>
      val url = playlist.getObject("external_urls").getString("spotify")
      val id = playlist.getString("id")
      val tracksResp =
        HttpJson.get(s"https://api.spotify.com/v1/playlists/$id/tracks?limit=3", headers = auth(token))
      val sample =
        if tracksResp.statusCode() >= 300 then "None"
        else
          Json.objects(DataObject.fromJson(tracksResp.body()), "items")
            .flatMap(Json.opt_object(_, "track"))
            .flatMap(Json.opt_string(_, "name"))
            .map(name => s"• $name")
            .mkString("\n")
      val embed = EmbedBuilder()
        .setColor(ExerinityCorpus.Accent)
        .setAuthor(playlist.getString("name"), null, null)
        .setThumbnail(imageUrl(playlist).orNull)
        .addField("Owner", Json.opt_object(playlist, "owner").flatMap(Json.opt_string(_, "display_name")).getOrElse("N/A"), true)
        .addField("Tracks", total(playlist, "tracks"), true)
        .addField("Sample", if sample.isEmpty then "None" else sample, false)
        .setFooter("Open in Spotify:")
        .setDescription(s"[Listen on Spotify]($url)")
        .build()
      event.getHook.editOriginalEmbeds(embed).setComponents(ActionRow.of(Button.link(url, "Spotify"))).queue()
    }

  private def artist(event: SlashCommandInteractionEvent, token: String): Unit =
    searchOne(event, token, "artist", event.getOption("name").getAsString) { artist =>
      val url = artist.getObject("external_urls").getString("spotify")
      val id = artist.getString("id")
      val topResp =
        HttpJson.get(s"https://api.spotify.com/v1/artists/$id/top-tracks?market=US", headers = auth(token))
      val top =
        if topResp.statusCode() >= 300 then "None"
        else
          Json.objects(DataObject.fromJson(topResp.body()), "tracks")
            .take(7)
            .map(t => s"• ${t.getString("name")}")
            .mkString("\n")
      val embed = EmbedBuilder()
        .setColor(ExerinityCorpus.Accent)
        .setAuthor(artist.getString("name"), null, null)
        .setThumbnail(imageUrl(artist).orNull)
        .addField("Genres", genreList(artist), true)
        .addField("Followers", total(artist, "followers"), true)
        .addField("Top Tracks", if top.isEmpty then "None" else top, false)
        .setFooter("Open in Spotify:")
        .setDescription(s"[Listen on Spotify]($url)")
        .build()
      event.getHook.editOriginalEmbeds(embed).setComponents(ActionRow.of(Button.link(url, "Spotify"))).queue()
    }

  private def album(event: SlashCommandInteractionEvent, token: String): Unit =
    searchOne(event, token, "album", event.getOption("name").getAsString) { album =>
      val url = album.getObject("external_urls").getString("spotify")
      val id = album.getString("id")
      val tracksResp = HttpJson.get(s"https://api.spotify.com/v1/albums/$id/tracks?limit=3", headers = auth(token))
      val tracks =
        if tracksResp.statusCode() >= 300 then "None"
        else
          Json.objects(DataObject.fromJson(tracksResp.body()), "items")
            .map(t => s"• ${t.getString("name")}")
            .mkString("\n")
      val embed = EmbedBuilder()
        .setColor(ExerinityCorpus.Accent)
        .setAuthor(album.getString("name"), null, null)
        .setThumbnail(imageUrl(album).orNull)
        .addField("Artist", stringList(album.getArray("artists"), "name").mkString(", "), true)
        .addField("Release", album.getString("release_date", "N/A"), true)
        .addField("Tracks", if tracks.isEmpty then "None" else tracks, false)
        .setFooter("Open in Spotify:")
        .setDescription(s"[Listen on Spotify]($url)")
        .build()
      event.getHook.editOriginalEmbeds(embed).setComponents(ActionRow.of(Button.link(url, "Spotify"))).queue()
    }

  private def searchOne(
      event: SlashCommandInteractionEvent,
      token: String,
      typ: String,
      query: String
  )(fn: DataObject => Unit): Unit =
    val enc = UrlCodec.encode(query)
    val resp =
      HttpJson.get(s"https://api.spotify.com/v1/search?q=$enc&type=$typ&limit=1", headers = auth(token))
    if resp.statusCode() >= 300 then no_results(event)
    else
      val data = DataObject.fromJson(resp.body())
      Json.opt_object(data, typ + "s").flatMap(Json.objects(_, "items").headOption) match
        case None       => no_results(event)
        case Some(item) => fn(item)

  private def total(o: DataObject, key: String): String =
    Json.opt_object(o, key).map(_.getInt("total", 0).toString).getOrElse("N/A")

  private def genreList(artist: DataObject): String =
    val genres = Json.strings(artist, "genres")
    if genres.isEmpty then "N/A" else genres.mkString(", ")

  private def stringList(arr: DataArray, field: String): Seq[String] =
    if arr == null then Seq.empty
    else if field.isEmpty then (0 until arr.length()).map(arr.getString(_))
    else (0 until arr.length()).map(i => arr.getObject(i).getString(field))

  private def imageUrl(o: DataObject): Option[String] =
    Json.objects(o, "images").headOption.flatMap(Json.opt_string(_, "url"))

  private def durate(ms: Int): String =
    val total = (ms / 1000.0).round.toInt
    f"${total / 60}:${total % 60}%02d"
