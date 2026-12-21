package com.exerinity.ex3.commands.tools

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.services.HttpJson
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData, SubcommandData}
import net.dv8tion.jda.api.interactions.components.ActionRow
import net.dv8tion.jda.api.interactions.components.buttons.Button
import net.dv8tion.jda.api.utils.data.DataObject

import java.awt.Color
import java.time.Instant

import scala.jdk.CollectionConverters._

object GuildCommand extends SlashCommand:

  def name: String = "guild"

  def data =
    Commands
      .slash(name, "🟩 TOOLS: get info about the guild")
      .addSubcommands(
        new SubcommandData("info", "🟩 TOOLS: get info about the guild").addOptions(
          OptionData(
            OptionType.STRING,
            "id",
            "the guild ID (optional, defaults to current guild and may not work)",
            false
          )
        ),
        new SubcommandData("icon", "🟩 TOOLS: get the guild icon"),
        new SubcommandData("banner", "🟩 TOOLS: get the guild banner"),
        new SubcommandData("splash", "🟩 TOOLS: get the guild splash")
      )

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    if !event.isFromGuild && event.getSubcommandName != "info" then
      event.replyEmbeds(red("This command can only be used in a server I am in :no_entry:")).queue()
      return
    event.getSubcommandName match
      case "info"   => handleInfo(event, ctx)
      case "icon"   => handleIcon(event)
      case "banner" => handleBanner(event)
      case "splash" => handleSplash(event)
      case _        => ()

  private def handleInfo(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    if !event.isFromGuild && Option(event.getOption("id")).forall(_.getAsString.isBlank) then
      event.replyEmbeds(red("This command can only be used in a server I am in :no_entry:")).queue()
      return
    val guildId =
      Option(event.getOption("id")).map(_.getAsString.trim).filter(_.nonEmpty).getOrElse(event.getGuild.getId)
    if !guildId.forall(_.isDigit) then
      event.replyEmbeds(red("That is not a valid guild ID :no_entry:")).setEphemeral(true).queue()
      return
    event.deferReply().queue(
      _ =>
        try
          val resp =
            HttpJson.get(
              s"https://discord.com/api/v10/guilds/$guildId?with_counts=true",
              headers = Map("Authorization" -> s"Bot ${ctx.config.token}")
            )
          if resp.statusCode() >= 300 then
            event.getHook.editOriginalEmbeds(red("Something went wrong :thinking:")).queue()
          else
            val data = DataObject.fromJson(resp.body())
            if data.isNull("id") then
              event.getHook.editOriginalEmbeds(red("Insufficient data returned")).queue()
            else
              replyGuildInfo(event, data)
        catch case _: Throwable => event.getHook.editOriginalEmbeds(red("Something went wrong :thinking:")).queue()
      ,
      _.printStackTrace()
    )

  private def replyGuildInfo(event: SlashCommandInteractionEvent, data: DataObject): Unit =
    val gid = data.getString("id")
    val iconURL =
      if data.isNull("icon") then None
      else Some(s"https://cdn.discordapp.com/icons/$gid/${data.getString("icon")}.png?size=1024")
    val bannerURL =
      if data.isNull("banner") then None
      else Some(s"https://cdn.discordapp.com/banners/$gid/${data.getString("banner")}.png?size=1024")
    val splashURL =
      if data.isNull("splash") then None
      else Some(s"https://cdn.discordapp.com/splashes/$gid/${data.getString("splash")}.png?size=1024")
    val discoverySplashURL =
      if data.isNull("discovery_splash") then None
      else
        Some(
          s"https://cdn.discordapp.com/discovery-splashes/$gid/${data.getString("discovery_splash")}.png?size=1024"
        )

    val base = EmbedBuilder().setColor(ExerinityCorpus.Accent).setTitle(data.getString("name", "Unknown Guild"))
    iconURL.foreach(base.setThumbnail)
    if !data.isNull("description") then base.setDescription(data.getString("description"))
    bannerURL.foreach(base.setImage)

    val fields = scala.collection.mutable.ArrayBuffer[(String, String, Boolean)]()
    fields += (("ID", gid, true))
    if !data.isNull("owner_id") then fields += (("Owner", s"<@${data.getString("owner_id")}> (${data.getString("owner_id")})", true))
    snowflakeTime(gid).foreach { instant =>
      fields += (("Created", s"${instant} (${ago(instant)})", true))
    }
    if !data.isNull("nsfw_level") then
      fields += (("NSFW", nsfwLevel(data.getInt("nsfw_level", 0)), true))
    if !data.isNull("verification_level") then
      fields += (("Verification", verificationLevel(data.getInt("verification_level", 0)), true))
    if !data.isNull("explicit_content_filter") then
      fields += (("Content filter", contentFilter(data.getInt("explicit_content_filter", 0)), true))
    if !data.isNull("default_message_notifications") then
      val v = if data.getInt("default_message_notifications") == 1 then "Mentions only" else "All messages"
      fields += (("Default notifications", v, true))
    val features = data.getArray("features")
    if features != null && !features.isEmpty then
      val list = (0 until features.length()).map(i => s"`${features.getString(i)}`").mkString(", ")
      fields += (("Features", list, false))
    if !data.isNull("premium_tier") then
      val boosts = if data.isNull("premium_subscription_count") then 0 else data.getInt("premium_subscription_count")
      fields += (("Boost tier", s"${premiumTier(data.getInt("premium_tier"))} ($boosts boosts)", true))
    if !data.isNull("approximate_member_count") then
      fields += (("Members", data.getInt("approximate_member_count").toString, true))
    if !data.isNull("approximate_presence_count") then
      fields += (("Online", data.getInt("approximate_presence_count").toString, true))
    if !data.isNull("region") then fields += (("Region", data.getString("region"), true))
    if !data.isNull("preferred_locale") then fields += (("Locale", data.getString("preferred_locale"), true))
    if !data.isNull("vanity_url_code") then fields += (("Vanity URL", data.getString("vanity_url_code"), true))

    channelField("AFK channel", data, "afk_channel_id").foreach(fields += _)
    channelField("System channel", data, "system_channel_id").foreach(fields += _)
    channelField("Rules channel", data, "rules_channel_id").foreach(fields += _)
    channelField("Public updates", data, "public_updates_channel_id").foreach(fields += _)
    channelField("Safety alerts", data, "safety_alerts_channel_id").foreach(fields += _)
    channelField("Widget channel", data, "widget_channel_id").foreach(fields += _)

    if !data.isNull("afk_timeout") then fields += (("AFK timeout", s"${data.getInt("afk_timeout")}s", true))
    if !data.isNull("max_members") then fields += (("Max members", data.getInt("max_members").toString, true))
    if !data.isNull("max_video_channel_users") then
      fields += (("Max video VC users", data.getInt("max_video_channel_users").toString, true))

    val embeds = fields.grouped(25).zipWithIndex.map { case (chunk, idx) =>
      val b =
        if idx == 0 then base
        else EmbedBuilder().setColor(ExerinityCorpus.Accent).setAuthor("continued...")
      chunk.foreach { case (n, v, inline) => b.addField(n, v, inline) }
      b.build()
    }.toSeq

    val buttons = Seq(
      iconURL.map(u => ("Icon", u)),
      bannerURL.map(u => ("Banner", u)),
      splashURL.map(u => ("Splash", u)),
      discoverySplashURL.map(u => ("Discovery splash", u))
    ).flatten.map { case (label, url) => Button.link(url, label) }
    val edit = event.getHook.editOriginalEmbeds(embeds.asJava)
    if buttons.nonEmpty then edit.setComponents(ActionRow.of(buttons*)).queue()
    else edit.queue()

  private def channelField(
      label: String,
      data: DataObject,
      key: String
  ): Option[(String, String, Boolean)] =
    if data.isNull(key) then None
    else Some((label, s"<#${data.getString(key)}> (${data.getString(key)})", true))

  private def handleIcon(event: SlashCommandInteractionEvent): Unit =
    val guild = event.getGuild
    Option(guild.getIconUrl) match
      case None =>
        event.replyEmbeds(red("This guild has no icon :no_entry:")).queue()
      case Some(url) =>
        val embed =
          EmbedBuilder().setColor(ExerinityCorpus.Accent).setTitle(guild.getName).setImage(url).setFooter(guild.getName).build()
        event
          .replyEmbeds(embed)
          .setComponents(ActionRow.of(Button.link(url, "Open in browser")))
          .queue()

  private def handleBanner(event: SlashCommandInteractionEvent): Unit =
    val guild = event.getGuild
    Option(guild.getBannerUrl) match
      case None =>
        event.replyEmbeds(red("This guild has no banner :no_entry:")).queue()
      case Some(url) =>
        val embed =
          EmbedBuilder().setColor(ExerinityCorpus.Accent).setTitle(guild.getName).setImage(url).setFooter(guild.getName).build()
        event
          .replyEmbeds(embed)
          .setComponents(ActionRow.of(Button.link(url, "Open in browser")))
          .queue()

  private def handleSplash(event: SlashCommandInteractionEvent): Unit =
    val guild = event.getGuild
    Option(guild.getSplashUrl) match
      case None =>
        event.replyEmbeds(red("This guild has no splash :no_entry:")).queue()
      case Some(url) =>
        val embed =
          EmbedBuilder().setColor(ExerinityCorpus.Accent).setTitle(guild.getName).setImage(url).setFooter(guild.getName).build()
        event
          .replyEmbeds(embed)
          .setComponents(ActionRow.of(Button.link(url, "Open in browser")))
          .queue()

  private val discordEpoch = 1420070400000L

  private def snowflakeTime(id: String): Option[Instant] =
    try
      val ts = (id.toLong >> 22) + discordEpoch
      Some(Instant.ofEpochMilli(ts))
    catch case _: Throwable => None

  private def ago(instant: Instant): String =
    val diff = (System.currentTimeMillis() - instant.toEpochMilli) / 1000.0
    if diff < 60 then s"${diff.toInt}s ago"
    else if diff < 3600 then s"${(diff / 60).toInt}m ago"
    else if diff < 86400 then s"${(diff / 3600).toInt}h ago"
    else s"${(diff / 86400).toInt}d ago"

  private def verificationLevel(n: Int): String = n match
    case 0 => "None"
    case 1 => "Must have verified email (level 1)"
    case 2 => "Must be registered for 5 minutes (level 2)"
    case 3 => "Must be a member for 10 minutes (level 3)"
    case 4 => "Must have a verified phone number (level 4)"
    case _ => "Unknown"

  private def contentFilter(n: Int): String = n match
    case 0 => "Off"
    case 1 => "No role members only"
    case 2 => "Everyone"
    case _ => "Unknown"

  private def nsfwLevel(n: Int): String = n match
    case 0 => "Default"
    case 1 => "Explicit"
    case 2 => "Safe"
    case 3 => "Age restricted"
    case _ => "Unknown"

  private def premiumTier(n: Int): String = n match
    case 0 => "None"
    case 1 => "Tier 1"
    case 2 => "Tier 2"
    case 3 => "Tier 3"
    case _ => "Unknown"

  private def red(text: String) = EmbedBuilder().setColor(Color.RED).setDescription(text).build()
