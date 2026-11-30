package com.exerinity.ex3.commands.`fun`

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.services.{CloudflareAi, HttpJson}
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}
import net.dv8tion.jda.api.utils.data.{DataArray, DataObject}

import java.awt.Color
import java.net.URLEncoder
import java.nio.charset.StandardCharsets
import java.time.Instant
import java.time.ZoneOffset
import java.time.format.DateTimeFormatter

object RoastMusicTasteCommand extends SlashCommand:

  def name: String = "roast-music-taste"

  private val aiTimeoutSeconds = 180L
  private val maxPromptChars = 12000
  private val lfmBase = "https://ws.audioscrobbler.com/2.0/"
  private val periods = Seq(
    ("7d", "7day"),
    ("90d", "3month"),
    ("180d", "6month"),
    ("365d", "12month"),
    ("all time", "overall")
  )
  private val topLimit = 15
  private val listLimit = 30

  private val systemPrompt =
    """The model is being used as a program to generate roasts for music tastes. Be mildly vulgar with some mild swearing, but it's all a joke. Do not say "sure" or "here is your roast". Roast the music information, with swearing, not censored. No asterisks. Keep it under 820 characters. Make at least four paragraphs. Keep it humorous with jabs and remarks."""

  def data =
    Commands
      .slash(name, "🟨 FUN: roast a last.fm user's taste in music")
      .addOptions(
        OptionData(OptionType.STRING, "user", "The last.fm username to roast", true)
      )

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    val user = event.getOption("user").getAsString
    (ctx.config.cloudflareApiKey, ctx.config.cloudflareAccountId, ctx.config.lastfmApiKey) match
      case (None, _, _) | (_, None, _) =>
        event.replyEmbeds(red("Cloudflare credentials are not configured :x:")).queue()
      case (_, _, None) =>
        event.replyEmbeds(red("Last.fm API key is not configured :x:")).queue()
      case (Some(apiKey), Some(accountId), Some(lfmKey)) =>
        event.reply("Fetching data...").queue(
          _ =>
            val hook = event.getHook
            Thread.startVirtualThread(() => runRoast(hook, user, apiKey, accountId, lfmKey))
          ,
          _.printStackTrace()
        )

  private def runRoast(
      hook: net.dv8tion.jda.api.interactions.InteractionHook,
      user: String,
      apiKey: String,
      accountId: String,
      lfmKey: String
  ): Unit =
    try
      val enc = URLEncoder.encode(user, StandardCharsets.UTF_8)
      val info = lfmGet(s"method=user.getInfo&user=$enc&api_key=$lfmKey&format=json")
      if info == null || !info.isNull("error") then notFound(hook, user)
      else
        val usr = info.getObject("user")
        if usr == null then notFound(hook, user)
        else
          val prompt = trimPrompt(buildLfmPrompt(usr, enc, lfmKey))
          hook.editOriginal("Rendering...").complete()
          CloudflareAi.chat(apiKey, accountId, systemPrompt, prompt, aiTimeoutSeconds) match
            case CloudflareAi.ChatResult.Fail(detail) =>
              hook
                .editOriginalEmbeds(
                  EmbedBuilder().setColor(ExerinityCorpus.Accent).setDescription(s"That didn't work.. try again?\n$detail").build()
                )
                .queue()
            case CloudflareAi.ChatResult.Ok(text) =>
              val embed = EmbedBuilder()
                .setColor(ExerinityCorpus.Accent)
                .setTitle(user)
                .setAuthor("Roast...", null, null)
                .setDescription(if text.nonEmpty then text else "Nothing was returned")
                .build()
              hook.editOriginalEmbeds(embed).queue()
    catch
      case _: Throwable => notFound(hook, user)

  private def buildLfmPrompt(usr: DataObject, enc: String, lfmKey: String): String =
    val sections = scala.collection.mutable.ArrayBuffer[String]()
    val name = usr.getString("name", enc)
    sections += s"Username: $name"
    val scrobbles = usr.getString("playcount", "0")
    val registered = formatRegistered(usr)
    sections += s"Account: $scrobbles scrobbles, registered $registered"
    leaderboard("Top Artists", periods.map { case (label, period) =>
      label -> formatNamed(
        arrayOf(lfmGet(s"method=user.getTopArtists&user=$enc&api_key=$lfmKey&period=$period&limit=$topLimit&format=json"), "topartists", "artist"),
        a => s"${a.getString("name", "?")} (${a.getString("playcount", "0")})"
      )
    }, sections)
    leaderboard("Top Albums", periods.map { case (label, period) =>
      label -> formatNamed(
        arrayOf(lfmGet(s"method=user.getTopAlbums&user=$enc&api_key=$lfmKey&period=$period&limit=$topLimit&format=json"), "topalbums", "album"),
        a => s"${a.getString("name", "?")} by ${artistName(a)} (${a.getString("playcount", "0")})"
      )
    }, sections)
    leaderboard("Top Tracks", periods.map { case (label, period) =>
      label -> formatNamed(
        arrayOf(lfmGet(s"method=user.getTopTracks&user=$enc&api_key=$lfmKey&period=$period&limit=$topLimit&format=json"), "toptracks", "track"),
        a => s"${a.getString("name", "?")} by ${artistName(a)} (${a.getString("playcount", "0")})"
      )
    }, sections)
    simpleList(
      "Recent Tracks",
      formatNamed(
        arrayOf(lfmGet(s"method=user.getRecentTracks&user=$enc&api_key=$lfmKey&limit=$listLimit&format=json"), "recenttracks", "track"),
        a => s"${a.getString("name", "?")} by ${artistName(a)}"
      ),
      sections
    )
    simpleList(
      "Loved Tracks",
      formatNamed(
        arrayOf(lfmGet(s"method=user.getLovedTracks&user=$enc&api_key=$lfmKey&limit=$listLimit&format=json"), "lovedtracks", "track"),
        a => s"${a.getString("name", "?")} by ${artistName(a)}"
      ),
      sections
    )
    simpleList("Obsessions", fetchObsessions(enc), sections)
    sections.mkString("\n")

  private def leaderboard(label: String, rows: Seq[(String, String)], sections: scala.collection.mutable.ArrayBuffer[String]): Unit =
    rows.foreach { case (period, list) =>
      if list.nonEmpty then sections += s"$label ($period): $list"
    }

  private def simpleList(label: String, list: String, sections: scala.collection.mutable.ArrayBuffer[String]): Unit =
    if list.nonEmpty then sections += s"$label: $list"

  private def formatNamed(arr: DataArray, fmt: DataObject => String): String =
    if arr == null || arr.isEmpty then ""
    else (0 until arr.length()).map(i => fmt(arr.getObject(i))).mkString("; ")

  private def artistName(o: DataObject): String =
    if o.isNull("artist") then "unknown"
    else
      try
        val a = o.getObject("artist")
        val n = a.getString("name", "")
        if n.nonEmpty then n else a.getString("#text", "unknown")
      catch
        case _: Throwable => o.getString("artist", "unknown")

  private def arrayOf(root: DataObject, wrap: String, item: String): DataArray =
    if root == null || root.isNull(wrap) then DataArray.empty()
    else
      val obj = root.getObject(wrap)
      if obj == null || obj.isNull(item) then DataArray.empty()
      else
        try obj.getArray(item)
        catch
          case _: Throwable =>
            val one = obj.getObject(item)
            if one == null then DataArray.empty()
            else DataArray.empty().add(one)

  private def lfmGet(qs: String): DataObject =
    val resp = HttpJson.get(s"$lfmBase?$qs", timeoutSeconds = 30L)
    if resp.statusCode() >= 300 then null
    else DataObject.fromJson(resp.body())

  private def fetchObsessions(enc: String): String =
    try
      val html = HttpJson
        .get(
          s"https://www.last.fm/user/$enc/obsessions",
          timeoutSeconds = 30L,
          headers = Map("User-Agent" -> "ex3-discord-bot")
        )
        .body()
      val nameRe = """class="chartlist-name"[^>]*>[\s\S]*?<a[^>]*>([^<]+)</a>""".r
      val artistRe = """class="chartlist-artist"[^>]*>[\s\S]*?<a[^>]*>([^<]+)</a>""".r
      val names = nameRe.findAllMatchIn(html).map(_.group(1).trim).toVector
      val artists = artistRe.findAllMatchIn(html).map(_.group(1).trim).toVector
      names
        .zipAll(artists, "", "")
        .take(listLimit)
        .collect { case (n, a) if n.nonEmpty => if a.nonEmpty then s"$n by $a" else n }
        .mkString("; ")
    catch
      case _: Throwable => ""

  private def formatRegistered(usr: DataObject): String =
    try
      val unix = usr.getObject("registered").getLong("unixtime", 0L)
      if unix <= 0 then "unknown"
      else DateTimeFormatter.ISO_LOCAL_DATE.withZone(ZoneOffset.UTC).format(Instant.ofEpochSecond(unix))
    catch
      case _: Throwable => "unknown"

  private def trimPrompt(text: String): String =
    if text.length <= maxPromptChars then text
    else text.take(maxPromptChars) + "\n...(truncated)"

  private def notFound(hook: net.dv8tion.jda.api.interactions.InteractionHook, user: String): Unit =
    hook
      .editOriginalEmbeds(EmbedBuilder().setColor(Color.RED).setDescription(s"Could not find the user **$user** :x:").build())
      .queue()

  private def red(text: String) = EmbedBuilder().setColor(Color.RED).setDescription(text).build()
