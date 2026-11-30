package com.exerinity.ex3.commands.tools

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.services.HttpJson
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}
import net.dv8tion.jda.api.interactions.components.ActionRow
import net.dv8tion.jda.api.interactions.components.buttons.Button
import net.dv8tion.jda.api.utils.data.{DataArray, DataObject}

import java.awt.Color
import java.text.NumberFormat

object BotCommand extends SlashCommand:

  def name: String = "bot"

  private val nf = NumberFormat.getIntegerInstance

  def data =
    Commands
      .slash(name, "🟩 TOOLS: get info on a bot")
      .addOptions(OptionData(OptionType.USER, "bot", "The bot to get info on", true))

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    val user = event.getOption("bot").getAsUser
    if !user.isBot then
      val embed = EmbedBuilder()
        .setColor(Color.RED)
        .setDescription("That user is not a bot :no_entry:")
        .setFooter("Use /user instead")
        .build()
      event.replyEmbeds(embed).queue()
      return

    event.deferReply().queue(
      _ =>
        try
          val response = HttpJson.get(s"https://japi.rest/discord/v1/application/${user.getId}")
          if response.statusCode() >= 300 then throw new RuntimeException("http error")
          val root = DataObject.fromJson(response.body())
          if root.isNull("data") then throw new RuntimeException("no data")
          val data = root.getObject("data")
          val app = if data.isNull("application") then null else data.getObject("application")
          val botData = if data.isNull("bot") then null else data.getObject("bot")
          val discovery = if data.isNull("app_discovery") then null else data.getObject("app_discovery")

          val title = if app == null then "Unknown bot" else app.getString("name", "Unknown bot")
          val desc = if app == null then "No description" else app.getString("description", "No description")
          val builder = EmbedBuilder().setColor(ExerinityCorpus.Accent).setTitle(title).setDescription(desc)
          if app != null && !app.isNull("iconURL") then builder.setThumbnail(app.getString("iconURL"))

          addIfPresent(builder, "Preamble", preamble(app, botData), inline = true)
          addIfPresent(builder, "Bot details", botDetails(app, botData, discovery), inline = true)
          addIfPresent(builder, "Guild info", guildInfo(app, discovery), inline = true)
          addIfPresent(builder, "Features", features(app, discovery), inline = false)
          addIfPresent(builder, "Directory entry", directory(discovery), inline = false)
          addIfPresent(builder, "Links", links(app, discovery), inline = false)

          val footer = footerText(root)
          if footer.nonEmpty then builder.setFooter(footer, null)

          val invite = if app != null && !app.isNull("installURL") then app.getString("installURL")
          else "https://exerinity.com/i/ex3"
          val website =
            if discovery != null && !discovery.isNull("directory_entry") then
              val entry = discovery.getObject("directory_entry")
              if !entry.isNull("external_urls") then
                objectsIn(entry.getArray("external_urls"))
                  .find(o => !o.isNull("name") && o.getString("name") == "Website")
                  .flatMap(o => if o.isNull("url") then None else Some(o.getString("url")))
              else None
            else None

          val row = ActionRow.of(
            Button.link(invite, "Invite"),
            Button.link(website.getOrElse("https://exerinity.com/ex3"), "Website")
          )

          event.getHook.editOriginalEmbeds(builder.build()).setComponents(row).queue()
        catch
          case _: Throwable =>
            val embed = EmbedBuilder().setColor(Color.RED).setDescription("Failed loading data for that bot").build()
            event.getHook.editOriginalEmbeds(embed).queue()
      ,
      _.printStackTrace()
    )

  private def objectsIn(array: DataArray): Seq[DataObject] =
    (0 until array.length()).map(array.getObject)

  private def addIfPresent(
      builder: EmbedBuilder,
      name: String,
      value: String,
      inline: Boolean
  ): Unit =
    if value.nonEmpty then builder.addField(name, value, inline)

  private def preamble(app: DataObject, botData: DataObject): String =
    val b = new StringBuilder
    if app != null && !app.isNull("id") then b.append(s"ID: ${app.getString("id")}\n")
    if app != null && !app.isNull("createdTimestamp") then
      val sec = app.getLong("createdTimestamp") / 1000
      b.append(s"Created: <t:$sec:R>\n")
    if app != null && !app.isNull("bot_public") then
      b.append(s"Public: ${if app.getBoolean("bot_public") then "Yes" else "No"}\n")
    if app != null && !app.isNull("bot_require_code_grant") then
      b.append(s"Requires code grant: ${if app.getBoolean("bot_require_code_grant") then "Yes" else "No"}\n")
    if app != null && !app.isNull("is_monetized") then
      b.append(s"Monetized: ${if app.getBoolean("is_monetized") then "Yes" else "No"}\n")
    if botData != null && !botData.isNull("approximate_guild_count") then
      b.append(s"Approximate guilds: ${nf.format(botData.getLong("approximate_guild_count"))}")
    b.toString.trim

  private def botDetails(app: DataObject, botData: DataObject, discovery: DataObject): String =
    val b = new StringBuilder
    if botData != null && !botData.isNull("username") && !botData.isNull("discriminator") then
      b.append(s"Username: ${botData.getString("username")}#${botData.getString("discriminator")}\n")
    if botData != null && !botData.isNull("public_flags_array") then
      b.append(s"Flags: ${stringsIn(botData.getArray("public_flags_array")).mkString(", ")}\n")
    if app != null && !app.isNull("tags") then
      b.append(s"Tags: ${stringsIn(app.getArray("tags")).mkString(", ")}\n")
    if discovery != null && !discovery.isNull("categories") then
      val names = objectsIn(discovery.getArray("categories")).flatMap(o => optString(o, "name"))
      b.append(s"Categories: ${names.mkString(", ")}")
    b.toString.trim

  private def guildInfo(app: DataObject, discovery: DataObject): String =
    val b = new StringBuilder
    if app != null && !app.isNull("guild_id") then b.append(s"Guild ID: ${app.getString("guild_id")}\n")
    if discovery != null && !discovery.isNull("guild") then
      val g = discovery.getObject("guild")
      if !g.isNull("name") then b.append(s"Guild name: ${g.getString("name")}\n")
      if !g.isNull("approximate_member_count") then
        b.append(s"Member count: ${nf.format(g.getLong("approximate_member_count"))}\n")
      if !g.isNull("approximate_presence_count") then
        b.append(s"Presence count: ${nf.format(g.getLong("approximate_presence_count"))}")
    b.toString.trim

  private def features(app: DataObject, discovery: DataObject): String =
    val b = new StringBuilder
    if app != null && !app.isNull("install_params") then
      val p = app.getObject("install_params")
      if !p.isNull("scopes") then b.append(s"Scopes: ${stringsIn(p.getArray("scopes")).mkString(", ")}\n")
      if !p.isNull("permissions") then b.append(s"Permissions: ${p.getString("permissions")}\n")
    if app != null && !app.isNull("flags_array") then
      b.append(s"Flags: ${stringsIn(app.getArray("flags_array")).mkString(", ")}\n")
    if discovery != null && !discovery.isNull("guild") then
      val g = discovery.getObject("guild")
      if !g.isNull("features") then b.append(s"Features: ${stringsIn(g.getArray("features")).mkString(", ")}")
    b.toString.trim

  private def directory(discovery: DataObject): String =
    if discovery == null || discovery.isNull("directory_entry") then ""
    else
      val e = discovery.getObject("directory_entry")
      val b = new StringBuilder
      if !e.isNull("guild_count") then b.append(s"Guild count: ${nf.format(e.getLong("guild_count"))}\n")
      if !e.isNull("short_description") then b.append(s"Short description: ${e.getString("short_description")}\n")
      if !e.isNull("supported_locales") then
        b.append(s"Supported locales: ${stringsIn(e.getArray("supported_locales")).mkString(", ")}")
      b.toString.trim

  private def links(app: DataObject, discovery: DataObject): String =
    val urls = scala.collection.mutable.ArrayBuffer.empty[String]
    if app != null then
      if !app.isNull("terms_of_service_url") then urls += s"[Terms](${app.getString("terms_of_service_url")})"
      if !app.isNull("privacy_policy_url") then urls += s"[Privacy](${app.getString("privacy_policy_url")})"
      if !app.isNull("installURL") then urls += s"[Invite](${app.getString("installURL")})"
    if discovery != null && !discovery.isNull("directory_entry") then
      val entry = discovery.getObject("directory_entry")
      if !entry.isNull("external_urls") then
        objectsIn(entry.getArray("external_urls")).foreach { u =>
          if !u.isNull("name") && !u.isNull("url") then urls += s"[${u.getString("name")}](${u.getString("url")})"
        }
    urls.mkString("\n")

  private def footerText(root: DataObject): String =
    val parts = scala.collection.mutable.ArrayBuffer.empty[String]
    if !root.isNull("cache_expiry") then parts += s"cache expiry: ${root.get("cache_expiry")}"
    if !root.isNull("cached") then parts += s"cached: ${root.getBoolean("cached")}"
    parts.mkString(" | ")

  private def stringsIn(array: DataArray): Seq[String] =
    (0 until array.length()).map(array.getString)

  private def optString(obj: DataObject, key: String): Option[String] =
    if obj.isNull(key) then None
    else Option(obj.getString(key, null)).filter(_.nonEmpty)
