package com.exerinity.ex3.commands.media

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.{Corpus, ExerinityCorpus}
import com.exerinity.ex3.services.{ComponentSessions, HttpJson}
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.events.interaction.component.StringSelectInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}
import net.dv8tion.jda.api.interactions.components.ActionRow
import net.dv8tion.jda.api.interactions.components.buttons.Button
import net.dv8tion.jda.api.interactions.components.selections.StringSelectMenu
import net.dv8tion.jda.api.utils.data.DataObject

import java.awt.Color
import java.net.URLEncoder
import java.nio.charset.StandardCharsets
import java.text.NumberFormat
import java.util.{Locale, UUID}

object RobloxCommand extends SlashCommand:

  private val Accent = new Color(0xe2, 0x23, 0x1a)

  def name: String = "roblox"

  def data =
    Commands
      .slash(name, "🟪 MEDIA: search roblox experiences")
      .addOptions(OptionData(OptionType.STRING, "query", "experience to search for", true))

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    event.deferReply().queue(
      _ => handleSearch(event),
      _.printStackTrace()
    )

  private def handleSearch(event: SlashCommandInteractionEvent): Unit =
    val query = event.getOption("query").getAsString.trim
    if query.isEmpty then
      event.getHook.editOriginalEmbeds(red("Query cannot be empty :x:")).queue()
    else
      try
        val games = searchGames(query)
        if games.isEmpty then failSearch(event)
          else
            val menu =
              StringSelectMenu
                .create("roblox_game_select")
                .setPlaceholder("Select an experience")
                .setMaxValues(1)
            games.foreach { g =>
              val universeId = gameUniverseId(g).toString
              val title = g.getString("name", "?").take(100)
              val playing = formatInt(g.getLong("playerCount", 0))
              val maturity = g.getString("ageRecommendationDisplayName", "").stripPrefix("Maturity: ")
              val desc =
                (if maturity.nonEmpty then s"$maturity - " else "") + s"$playing playing"
              menu.addOption(title, universeId, desc.take(100))
            }
            val embed =
              EmbedBuilder()
                .setColor(Accent)
                .setDescription(s"""Results for "$query":""")
                .build()
            val row = ActionRow.of(menu.build())
            event.getHook.editOriginalEmbeds(embed).setComponents(row).queue { message =>
              ComponentSessions.putRobloxGame(
                message.getIdLong,
                ComponentSessions.RobloxGameSession(event.getUser.getIdLong),
                60000L
              )
            }
      catch case _: Throwable => failSearch(event)

  def onGameSelect(event: StringSelectInteractionEvent): Unit =
    val session = ComponentSessions.getRobloxGame(event.getMessageIdLong)
    if session == null then
      event.replyEmbeds(red("This menu expired :no_entry:")).setEphemeral(true).queue()
      return
    if event.getUser.getIdLong != session.userId then
      event.replyEmbeds(red("This is not for you")).setEphemeral(true).queue()
      return
    val universeId = event.getValues.get(0)
    ComponentSessions.removeRobloxGame(event.getMessageIdLong)
    event.deferEdit().queue(
      _ =>
        try
          val (embed, pageUrl) = buildExperienceEmbed(universeId)
          val row = ActionRow.of(Button.link(pageUrl, "Open on Roblox"))
          event.getHook.editOriginalEmbeds(embed).setComponents(row).queue()
        catch case _: Throwable => event.getHook.editOriginal("Error").setComponents().queue()
      ,
      _.printStackTrace()
    )

  private def buildExperienceEmbed(universeId: String): (net.dv8tion.jda.api.entities.MessageEmbed, String) =
    val gamesResp = HttpJson.get(s"https://games.roblox.com/v1/games?universeIds=$universeId")
    if gamesResp.statusCode() >= 300 then throw new IllegalStateException("games")
    val gamesArr = DataObject.fromJson(gamesResp.body()).getArray("data")
    if gamesArr == null || gamesArr.isEmpty then throw new IllegalStateException("missing")
    val game = gamesArr.getObject(0)

    val iconResp =
      HttpJson.get(
        s"https://thumbnails.roblox.com/v1/games/icons?universeIds=$universeId" +
          "&returnPolicy=PlaceHolder&size=512x512&format=Png&isCircular=false"
      )
    val thumbUrl =
      if iconResp.statusCode() < 300 then
        val iconData = DataObject.fromJson(iconResp.body()).getArray("data")
        if iconData != null && !iconData.isEmpty then iconData.getObject(0).getString("imageUrl", null)
        else null
      else null

    val votesResp = HttpJson.get(s"https://games.roblox.com/v1/games/votes?universeIds=$universeId")
    val (upVotes, downVotes) =
      if votesResp.statusCode() < 300 then
        val votesArr = DataObject.fromJson(votesResp.body()).getArray("data")
        if votesArr != null && !votesArr.isEmpty then
          val v = votesArr.getObject(0)
          (v.getLong("upVotes", 0), v.getLong("downVotes", 0))
        else (0L, 0L)
      else (0L, 0L)

    val path = game.getString("canonicalUrlPath", s"/games/$universeId")
    val pageUrl = s"https://www.roblox.com$path"
    val creator = game.getObject("creator")
    val creatorName = if creator != null then creator.getString("name", "-") else "-"
    val creatorUrl =
      if creator == null || creator.isNull("id") then pageUrl
      else if creator.getString("type", "") == "Group" then s"https://www.roblox.com/groups/${creator.getLong("id")}"
      else s"https://www.roblox.com/users/${creator.getLong("id")}/profile"
    val verified =
      if creator != null && creator.getBoolean("hasVerifiedBadge", false) then " :ballot_box_with_check:" else ""

    val genreL1 = game.getString("genre_l1", "")
    val genreL2 = game.getString("genre_l2", "")
    val genreCombined = Seq(genreL1, genreL2).filter(_.nonEmpty).mkString(" - ")
    val genre = if genreCombined.nonEmpty then genreCombined else game.getString("genre", "-")

    val totalVotes = upVotes + downVotes
    val approval =
      if totalVotes == 0 then "-"
      else
        f"${upVotes.toDouble / totalVotes * 100}%.1f%% (:thumbsup: ${formatInt(upVotes)} / :thumbsdown: ${formatInt(downVotes)})"

    val price =
      if game.isNull("price") then "Free"
      else formatInt(game.getLong("price", 0)) + " Robux"

    val desc = game.getString("description", "").trim
    val builder = EmbedBuilder()
      .setColor(ExerinityCorpus.Accent)
      .setTitle(game.getString("name", ""), pageUrl)
      .addField("Playing now", formatInt(game.getLong("playing", 0)), true)
      .addField("Visits", formatInt(game.getLong("visits", 0)), true)
      .addField("Favorites", formatInt(game.getLong("favoritedCount", 0)), true)
      .addField("Max players", game.getInt("maxPlayers", 0).toString, true)
      .addField("Price", price, true)
      .addField("Approval", approval, true)
      .addField("Genre", genre, true)
      .addField("Creator", s"[$creatorName$verified]($creatorUrl)", true)
      .addField("Created", formatTimestamp(game.getString("created", "")), true)
      .addField("Updated", formatTimestamp(game.getString("updated", "")), true)
      .addField("Universe ID", universeId, true)
      .addField("Place ID", game.getLong("rootPlaceId", 0).toString, true)
    if desc.nonEmpty then builder.setDescription(desc.take(3500))
    if thumbUrl != null && thumbUrl.nonEmpty then builder.setThumbnail(thumbUrl)
    (builder.build(), pageUrl)

  private def searchGames(query: String): Seq[DataObject] =
    val sessionId = UUID.randomUUID().toString
    val enc = URLEncoder.encode(query, StandardCharsets.UTF_8)
    val headers = Map("Accept" -> "application/json")
    val base =
      s"https://apis.roblox.com/search-api/omni-search" +
        s"?sessionId=$sessionId&verticalType=Game&searchQuery=$enc" +
        s"&globalSessionId=$sessionId&catalogSessionId=$sessionId&pageToken="

    var pageToken = ""
    var pages = 0
    val collected = scala.collection.mutable.ArrayBuffer.empty[DataObject]
    while pages < 4 && collected.size < 80 do
      val pageEnc = URLEncoder.encode(pageToken, StandardCharsets.UTF_8)
      val resp = HttpJson.get(base + pageEnc, headers = headers)
      if resp.statusCode() >= 300 then return rankSearchGames(query, collected.toSeq).take(10)
      val root = DataObject.fromJson(resp.body())
      collected ++= gamesFromPage(root)
      pageToken = root.getString("nextPageToken", "")
      pages += 1
      if pageToken.isEmpty then pages = 4

    rankSearchGames(query, collected.toSeq).take(10)

  private def gamesFromPage(root: DataObject): Seq[DataObject] =
    val results = root.getArray("searchResults")
    if results == null then Seq.empty
    else
      (0 until results.length()).flatMap { i =>
        val contents = results.getObject(i).getArray("contents")
        if contents == null then Seq.empty
        else
          (0 until contents.length()).map(contents.getObject).filter { o =>
            o.getString("contentType", "") == "Game" && gameUniverseId(o) > 0
          }
      }

  private def rankSearchGames(query: String, games: Seq[DataObject]): Seq[DataObject] =
    games
      .groupBy(gameUniverseId)
      .values
      .map(_.head)
      .toSeq
      .sortBy { g =>
        val score = relevanceScore(g.getString("name", ""), query, g.getLong("playerCount", 0))
        (-score._1, -score._2, -score._3, -score._4, -score._5)
      }

  private def relevanceScore(name: String, query: String, playerCount: Long): (Int, Int, Int, Int, Long) =
    val normalizedName = normalizeForMatch(name)
    val normalizedQuery = normalizeForMatch(query)
    val tokens = normalizedQuery.split(" ").filter(_.nonEmpty).toSeq
    val exactPhrase = if normalizedQuery.nonEmpty && normalizedName.contains(normalizedQuery) then 1 else 0
    val tokenHits = tokens.count(normalizedName.contains)
    val allTokens = if tokens.nonEmpty && tokenHits == tokens.length then 1 else 0
    val startsWithFirst = if tokens.nonEmpty && normalizedName.startsWith(tokens.head) then 1 else 0
    val nameEqualsQuery = if normalizedName == normalizedQuery then 1 else 0
    (nameEqualsQuery, exactPhrase, allTokens, tokenHits + startsWithFirst, playerCount)

  private def normalizeForMatch(text: String): String =
    val lower = text.toLowerCase(java.util.Locale.ROOT)
    val stripped = lower.replaceAll("[^a-z0-9\\s]", " ")
    stripped.replaceAll("\\s+", " ").trim

  private def gameUniverseId(o: DataObject): Long =
    if !o.isNull("universeId") then o.getLong("universeId")
    else if !o.isNull("contentId") then o.getLong("contentId")
    else 0L

  private def formatInt(n: Long): String =
    NumberFormat.getIntegerInstance(Locale.US).format(n)

  private def formatTimestamp(iso: String): String =
    if iso == null || iso.isEmpty then "-"
    else if iso.contains("T") then s"<t:${java.time.Instant.parse(iso).getEpochSecond}:R>"
    else iso.take(10)

  private def failSearch(event: SlashCommandInteractionEvent): Unit =
    event.getHook.editOriginalEmbeds(red("No results :no_entry:")).queue()

  private def red(text: String) = EmbedBuilder().setColor(Color.RED).setDescription(text).build()