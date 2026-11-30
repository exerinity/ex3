package com.exerinity.ex3.commands.media

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.services.{ComponentSessions, HttpJson}
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.events.interaction.component.StringSelectInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.components.selections.StringSelectMenu
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData, SubcommandData}
import net.dv8tion.jda.api.interactions.components.ActionRow
import net.dv8tion.jda.api.interactions.components.buttons.Button
import net.dv8tion.jda.api.utils.data.{DataArray, DataObject}

import java.awt.Color
import java.net.URLEncoder
import java.nio.charset.StandardCharsets
import scala.util.matching.Regex

object SteamCommand extends SlashCommand:

  def name: String = "steam"

  private val steamIdPattern: Regex = """^\d{17}$""".r

  def data =
    Commands
      .slash(name, "🟪 MEDIA: steam")
      .addSubcommands(
        new SubcommandData("user", "🟪 MEDIA: get info on a steam user").addOptions(
          OptionData(OptionType.STRING, "id", "steam ID or vanity URL", true)
        ),
        new SubcommandData("game", "🟪 MEDIA: get info on a steam game").addOptions(
          OptionData(OptionType.STRING, "query", "query for a game", true)
        )
      )

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    ctx.config.steamKey match
      case None =>
        event.replyEmbeds(red("Steam API key is not configured :x:")).queue()
      case Some(apiKey) =>
        event.deferReply().queue(
          _ =>
            event.getSubcommandName match
              case "user" => handleUser(event, apiKey)
              case "game" => handleGame(event)
              case _      => ()
          ,
          _.printStackTrace()
        )

  private def handleUser(event: SlashCommandInteractionEvent, apiKey: String): Unit =
    val input = event.getOption("id").getAsString.trim
    val steamId =
      steamIdPattern.findFirstIn(input) match
        case Some(id) => Right(id)
        case None     => resolveVanity(apiKey, input)
    steamId match
      case Left(msg) =>
        event.getHook.editOriginalEmbeds(red(msg)).queue()
      case Right(sid) =>
        try fetchPlayer(event, apiKey, sid)
        catch case _: Throwable => event.getHook.editOriginalEmbeds(red("Error fetching user :x:")).queue()

  private def resolveVanity(apiKey: String, vanity: String): Either[String, String] =
    val enc = URLEncoder.encode(vanity, StandardCharsets.UTF_8)
    val resp =
      HttpJson.get(
        s"https://api.steampowered.com/ISteamUser/ResolveVanityURL/v0001/?key=$apiKey&vanityurl=$enc"
      )
    if resp.statusCode() >= 300 then Left("Vanity URL failed to resolve.")
    else
      val data = DataObject.fromJson(resp.body())
      val response = data.getObject("response")
      if response.getInt("success", 0) == 1 then Right(response.getString("steamid"))
      else Left("Vanity URL failed to resolve.")

  private def fetchPlayer(event: SlashCommandInteractionEvent, apiKey: String, steamId: String): Unit =
    val resp =
      HttpJson.get(
        s"https://api.steampowered.com/ISteamUser/GetPlayerSummaries/v0002/?key=$apiKey&steamids=$steamId"
      )
    val data = DataObject.fromJson(resp.body())
    val players = data.getObject("response").getArray("players")
    if players == null || players.isEmpty then
      event.getHook.editOriginalEmbeds(red("No player found :no_entry:")).queue()
    else
      val p = players.getObject(0)
      val userEmbed = EmbedBuilder()
        .setColor(ExerinityCorpus.Accent)
        .setTitle(p.getString("personaname"))
        .setUrl(p.getString("profileurl"))
        .setThumbnail(p.getString("avatarfull"))
        .addField("ID", steamId, false)
        .addField("Status", if p.getInt("personastate", 0) == 0 then "Offline" else "Online", true)
      if !p.isNull("timecreated") then
        userEmbed.addField("Profile created", s"<t:${p.getLong("timecreated")}:R>", true)
      optStr(p, "gameextrainfo").foreach(g => userEmbed.addField("Playing", g, true))
      optStr(p, "realname").foreach(userEmbed.setAuthor(_, null, null))
      optStr(p, "loccountrycode").foreach { cc =>
        userEmbed.addField("Location", s":flag_${cc.toLowerCase}:", true)
      }
      val aliasesEmbed = buildAliases(p)
      val groupsEmbed = buildGroups(apiKey, p, steamId)
      val gamesEmbed = buildTopGames(event, apiKey, steamId)
      val row = ActionRow.of(Button.link(s"https://steamcommunity.com/profiles/$steamId", "Open"))
      val embeds = Seq(Some(userEmbed.build()), aliasesEmbed, groupsEmbed, gamesEmbed).flatten
      event.getHook.editOriginalEmbeds(embeds*).setComponents(row).queue()

  private def buildAliases(p: DataObject): Option[net.dv8tion.jda.api.entities.MessageEmbed] =
    val profileUrl = p.getString("profileurl", "")
    if profileUrl.isEmpty then None
    else
      try
        val resp = HttpJson.get(s"$profileUrl/ajaxaliases/")
        if resp.statusCode() >= 300 then None
        else
          val arr = DataArray.fromJson(resp.body())
          if arr.isEmpty then None
          else
            val lines = (0 until arr.length()).map { i =>
              val a = arr.getObject(i)
              s"**${a.getString("newname")}** (${a.getString("timechanged")})"
            }
            Some(
              EmbedBuilder()
                .setColor(ExerinityCorpus.Accent)
                .setTitle("Previous aliases")
                .setDescription(lines.mkString("\n"))
                .build()
            )
      catch case _: Throwable => None

  private def buildGroups(
      apiKey: String,
      p: DataObject,
      steamId: String
  ): Option[net.dv8tion.jda.api.entities.MessageEmbed] =
    try
      val resp =
        HttpJson.get(
          s"https://api.steampowered.com/ISteamUser/GetUserGroupList/v1/?key=$apiKey&steamid=$steamId"
        )
      val groups =
        objectsIn(DataObject.fromJson(resp.body()).getObject("response").getArray("groups"))
          .flatMap(o => if o.isNull("gid") then None else Some(o.getString("gid")))
      if groups.isEmpty then None
      else
        val shown = groups.take(50)
        val items = shown.zipWithIndex.map { case (gid, i) =>
          val name = resolveGroupName(gid)
          val link = s"[$name](https://steamcommunity.com/gid/$gid)"
          if i % 2 == 1 then s"**$link**" else link
        }
        val vanity = optStr(p, "vanityurl")
        val groupsUrl = vanity match
          case Some(v) => s"https://steamcommunity.com/id/$v/groups/"
          case None    => s"https://steamcommunity.com/profiles/$steamId/groups/"
        val desc =
          if groups.size > 50 then (items :+ s"**[..${groups.size - 50} more]($groupsUrl)**").mkString(", ")
          else items.mkString(", ")
        Some(EmbedBuilder().setColor(ExerinityCorpus.Accent).setTitle("Groups").setUrl(groupsUrl).setDescription(desc).build())
    catch case _: Throwable => None

  private val groupNamePattern: Regex =
    """<groupName><!\[CDATA\[(.*?)\]\]></groupName>""".r

  private def resolveGroupName(gid: String): String =
    try
      val resp = HttpJson.get(s"https://steamcommunity.com/gid/$gid/memberslistxml/?xml=1", timeoutSeconds = 15)
      if resp.statusCode() >= 300 then gid
      else groupNamePattern.findFirstMatchIn(resp.body()).map(_.group(1)).getOrElse(gid)
    catch case _: Throwable => gid

  private def buildTopGames(
      event: SlashCommandInteractionEvent,
      apiKey: String,
      steamId: String
  ): Option[net.dv8tion.jda.api.entities.MessageEmbed] =
    try
      val resp =
        HttpJson.get(
          s"https://api.steampowered.com/IPlayerService/GetOwnedGames/v1/?key=$apiKey&steamid=$steamId&include_appinfo=true&include_played_free_games=true"
        )
      val gamesArr = DataObject.fromJson(resp.body()).getObject("response").getArray("games")
      if gamesArr == null || gamesArr.isEmpty then None
      else
        val games = objectsIn(gamesArr).sortBy(-_.getInt("playtime_forever", 0)).take(5)
        val lines = games.map { g =>
          val hours = g.getInt("playtime_forever", 0) / 60
          val lastPlayed =
            if g.isNull("rtime_last_played") then "Unknown"
            else s"<t:${g.getLong("rtime_last_played")}:D>"
          val ach = fetchAchievements(apiKey, steamId, g.getInt("appid", 0)).getOrElse("No")
          s"**${g.getString("name")}**\n$ach achievements - $hours hours - last played $lastPlayed"
        }
        Some(EmbedBuilder().setColor(ExerinityCorpus.Accent).setTitle("Top games").setDescription(lines.mkString("\n\n")).build())
    catch case _: Throwable => None

  private def fetchAchievements(apiKey: String, steamId: String, appId: Int): Option[String] =
    try
      val resp =
        HttpJson.get(
          s"https://api.steampowered.com/ISteamUserStats/GetPlayerAchievements/v1/?key=$apiKey&steamid=$steamId&appid=$appId"
        )
      val stats = DataObject.fromJson(resp.body()).getObject("playerstats")
      val ach = stats.getArray("achievements")
      if ach == null then None
      else
        val unlocked = objectsIn(ach).count(_.getInt("achieved", 0) == 1)
        Some(s"$unlocked/${ach.length()}")
    catch case _: Throwable => None

  private def handleGame(event: SlashCommandInteractionEvent): Unit =
    val query = event.getOption("query").getAsString
    val enc = URLEncoder.encode(query, StandardCharsets.UTF_8)
    try
      val resp = HttpJson.get(s"https://store.steampowered.com/api/storesearch/?cc=us&l=en&term=$enc&format=json")
      if resp.statusCode() >= 300 then failGame(event)
      else
        val items = DataObject.fromJson(resp.body()).getArray("items")
        if items == null || items.isEmpty then failGame(event)
        else
          val menu =
            StringSelectMenu
              .create("steam_game_select")
              .setPlaceholder("Select a game")
              .setMaxValues(1)
          val count = math.min(25, items.length())
          (0 until count).foreach { i =>
            val g = items.getObject(i)
            menu.addOption(g.getString("name", "?").take(100), g.getInt("id", 0).toString)
          }
          val embed =
            EmbedBuilder()
              .setColor(Color.WHITE)
              .setDescription(s"""Results for "$query":""")
              .build()
          val row = ActionRow.of(menu.build())
          event.getHook.editOriginalEmbeds(embed).setComponents(row).queue { message =>
            ComponentSessions.putSteamGame(
              message.getIdLong,
              ComponentSessions.SteamGameSession(event.getUser.getIdLong),
              15000L
            )
          }
    catch case _: Throwable => failGame(event)

  def onGameSelect(event: StringSelectInteractionEvent): Unit =
    val session = ComponentSessions.getSteamGame(event.getMessageIdLong)
    if session == null then
      event.replyEmbeds(red("This menu expired :no_entry:")).setEphemeral(true).queue()
      return
    if event.getUser.getIdLong != session.userId then
      event.replyEmbeds(red("This is not for you")).setEphemeral(true).queue()
      return
    val appId = event.getValues.get(0)
    ComponentSessions.removeSteamGame(event.getMessageIdLong)
    event.deferEdit().queue(
      _ =>
        try
          val resp =
            HttpJson.get(s"https://store.steampowered.com/api/appdetails/?appids=$appId&cc=us&l=en")
          if resp.statusCode() >= 300 then
            event.getHook.editOriginal("Error").setComponents().queue()
          else
            val root = DataObject.fromJson(resp.body())
            val entry = root.getObject(appId)
            if entry == null || !entry.getBoolean("success", false) then
              event.getHook.editOriginal("Error").setComponents().queue()
            else
              val game = buildGameEmbed(appId, entry.getObject("data"))
              event.getHook.editOriginalEmbeds(game).setComponents().queue()
        catch case _: Throwable => event.getHook.editOriginal("Error").setComponents().queue()
      ,
      _.printStackTrace()
    )

  private def buildGameEmbed(appId: String, data: DataObject): net.dv8tion.jda.api.entities.MessageEmbed =
    val platforms = data.getObject("platforms")
    def platformYes(key: String): String =
      if platforms != null && platforms.getBoolean(key, false) then "Yes" else "No"
    val price =
      Option(data.getObject("price_overview"))
        .map(_.getString("final_formatted", "Free"))
        .getOrElse("Free")
    val meta =
      Option(data.getObject("metacritic"))
        .map(_.getInt("score", 0).toString)
        .getOrElse("No Metacritic review")
    val genres = objectsIn(data.getArray("genres")).map(_.getString("description", "")).filter(_.nonEmpty).mkString(", ")
    val developers = stringsIn(data.getArray("developers")).mkString(", ")
    val publishers = stringsIn(data.getArray("publishers")).mkString(", ")
    val release =
      Option(data.getObject("release_date")).map(_.getString("date", "")).getOrElse("")
    val builder = EmbedBuilder()
      .setColor(ExerinityCorpus.Accent)
      .setTitle(data.getString("name", ""))
      .setUrl(s"https://store.steampowered.com/app/$appId")
      .setDescription(data.getString("short_description", ""))
      .setImage(data.getString("header_image", ""))
      .addField("Price", price, true)
      .addField("Metacritic", meta, true)
      .addField("Genres", if genres.nonEmpty then genres else "-", false)
      .addField("Developers", if developers.nonEmpty then developers else "-", true)
      .addField("Publishers", if publishers.nonEmpty then publishers else "-", true)
      .addField("Release date", if release.nonEmpty then release else "-", true)
      .addField(
        "Supported systems",
        s"Windows: ${platformYes("windows")}\nMac: ${platformYes("mac")}\nLinux: ${platformYes("linux")}",
        false
      )
    builder.build()

  private def stringsIn(array: DataArray): Seq[String] =
    if array == null then Seq.empty else (0 until array.length()).map(array.getString)

  private def failGame(event: SlashCommandInteractionEvent): Unit =
    event.getHook.editOriginalEmbeds(red("No results :no_entry:")).queue()

  private def objectsIn(array: DataArray): Seq[DataObject] =
    if array == null then Seq.empty else (0 until array.length()).map(array.getObject)

  private def optStr(o: DataObject, key: String): Option[String] =
    if o.isNull(key) then None
    else Option(o.getString(key, null)).filter(_.nonEmpty)

  private def red(text: String) = EmbedBuilder().setColor(Color.RED).setDescription(text).build()
