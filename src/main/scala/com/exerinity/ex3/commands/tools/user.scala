package com.exerinity.ex3.commands.tools

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.services.HttpJson
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.entities.User
import net.dv8tion.jda.api.entities.User.UserFlag
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData, SubcommandData}
import net.dv8tion.jda.api.interactions.components.ActionRow
import net.dv8tion.jda.api.interactions.components.buttons.Button
import net.dv8tion.jda.api.utils.data.DataObject

import java.awt.Color
import java.time.Instant
import java.time.temporal.ChronoUnit

import scala.jdk.CollectionConverters.*

object UserCommand extends SlashCommand:

  private val ApiBase = "https://discord.com/api/v10"
  private val DiscordUserAgent = "DiscordBot (https://exerinity.com/ex3, 2.0.0)"

  private val MemberFlags: Seq[(Int, String)] = Seq(
    (1 << 0, "Rejoined"),
    (1 << 1, "Completed onboarding"),
    (1 << 2, "Bypasses verification"),
    (1 << 3, "Started onboarding"),
    (1 << 6, "Started home actions"),
    (1 << 7, "Completed home actions"),
    (1 << 8, "Automod quarantined username")
  )

  def name: String = "user"

  def data =
    Commands
      .slash(name, "🟩 TOOLS: get info on a user")
      .addSubcommands(
        new SubcommandData("banner", "🟩 TOOLS: get a user's banner").addOptions(
          OptionData(OptionType.USER, "user", "user to get banner from - if left blank, it will return your own", false)
        ),
        new SubcommandData("info", "🟩 TOOLS: get info on a user").addOptions(
          OptionData(OptionType.USER, "user", "user to get info about - if left blank, it will return info on yourself", false)
        ),
        new SubcommandData("decoration", "🟩 TOOLS: get a user's avatar decoration").addOptions(
          OptionData(OptionType.USER, "user", "user to get decoration from - if left blank, it will return your own", false)
        ),
        new SubcommandData("avatar", "🟩 TOOLS: get a user's avatar").addOptions(
          OptionData(OptionType.USER, "user", "user to get avatar from - if left blank, it will return your own", false)
        )
      )

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    event.getSubcommandName match
      case "banner"     => banner(event, ctx)
      case "info"       => info(event, ctx)
      case "decoration" => decoration(event, ctx)
      case "avatar"     => avatar(event)
      case _            => ()

  private def targetUser(event: SlashCommandInteractionEvent): User =
    Option(event.getOption("user")).map(_.getAsUser).getOrElse(event.getUser)

  private def displayTag(user: User): String =
    if isNewStyleUsername(user.getDiscriminator) then s"@${user.getName}"
    else s"${user.getName}#${user.getDiscriminator}"

  private def isNewStyleUsername(discriminator: String): Boolean =
    discriminator.isEmpty || discriminator == "0" || discriminator == "0000"

  private def banner(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    val resolved = targetUser(event)
    val userId = resolved.getId
    event.deferReply().queue(
      _ =>
        val data = resolveApiUser(ctx.config.token, resolved)
        bannerUrl(userId, data) match
              case None =>
                val msg =
                  if userId == event.getUser.getId then "You don't have a banner"
                  else "This user doesn't have a banner"
                event.getHook.editOriginalEmbeds(red(s"$msg :no_entry:")).queue()
              case Some(bannerURL) =>
                val thumb = avatarUrl(userId, data, None, None)
                val embed = EmbedBuilder()
                  .setColor(accentFromUser(data).getOrElse(ExerinityCorpus.Accent))
                  .setAuthor(displayTagFromApi(data, resolved), thumb)
                  .setFooter("Open in browser as:")
                  .setImage(s"$bannerURL?size=4096")
                  .build()
                val row = ActionRow.of(
                  Button.link(s"$bannerURL?size=4096", "Largest size"),
                  Button.link(s"$bannerURL?size=1024", "Medium sized"),
                  Button.link(s"$bannerURL?size=16", "Smallest size")
                )
                event.getHook.editOriginalEmbeds(embed).setComponents(row).queue()
      ,
      _.printStackTrace()
    )

  private def avatar(event: SlashCommandInteractionEvent): Unit =
    val user = targetUser(event)
    val url = user.getEffectiveAvatarUrl
    val embed = EmbedBuilder()
      .setColor(ExerinityCorpus.Accent)
      .setAuthor(displayTag(user), url)
      .setFooter("Open in browser as:")
      .setImage(user.getEffectiveAvatarUrl + "?size=4096")
      .build()
    val row = ActionRow.of(
      Button.link(user.getEffectiveAvatarUrl + "?size=4096", "Largest size"),
      Button.link(user.getEffectiveAvatarUrl + "?size=1024", "Medium sized"),
      Button.link(user.getEffectiveAvatarUrl + "?size=16", "Smallest size")
    )
    event.replyEmbeds(embed).setComponents(row).queue()

  private def info(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    val resolved = targetUser(event)
    val userId = resolved.getId
    event.deferReply().queue(
      _ =>
        try
          val token = ctx.config.token.trim
          val user = resolveApiUser(token, resolved)
          val guildId = if event.isFromGuild then Some(event.getGuild.getId) else None
          val member = guildId.flatMap(gid => discordFetch(token, s"/guilds/$gid/members/$userId"))
          val guild = guildId.flatMap(gid => discordFetch(token, s"/guilds/$gid"))
          editInfoReply(event, resolved, user, member, guild, guildId)
        catch
          case e: Throwable =>
            e.printStackTrace()
            event.getHook.editOriginalEmbeds(red("No results :no_entry:")).queue()
      ,
      _.printStackTrace()
    )

  private def editInfoReply(
      event: SlashCommandInteractionEvent,
      resolved: User,
      user: DataObject,
      member: Option[DataObject],
      guild: Option[DataObject],
      guildId: Option[String]
  ): Unit =
    val userId = resolved.getId
    val created = resolved.getTimeCreated.toInstant
    val createdSec = created.getEpochSecond
    val age = ageString(created)
    val accentColor = accentFromUser(user).getOrElse(ExerinityCorpus.Accent)
    val publicFlags =
      if user.isNull("public_flags") then resolved.getFlagsRaw else intField(user, "public_flags")
    val verified =
      UserFlag.getFlags(publicFlags).contains(UserFlag.VERIFIED_BOT) ||
        UserFlag.getFlags(publicFlags).contains(UserFlag.VERIFIED_DEVELOPER)
    val isBot = if user.isNull("bot") then resolved.isBot else safeBoolean(user, "bot")
    val globalAvatar = avatarUrl(userId, user, None, None)
    val serverAvatar =
      for
        gid <- guildId
        m <- member
      yield avatarUrl(userId, user, Some(gid), Some(m))
    val banner = bannerUrl(userId, user)
    val embed = EmbedBuilder()
      .setColor(accentColor)
      .setFooter(s"$age old")
      .setTitle(displayTitle(user, resolved))
      .setAuthor(displayTagFromApi(user, resolved), globalAvatar)
      .addField(":heavy_plus_sign: Account created", s"<t:$createdSec:R>", true)
      .addField(
        ":scales: Yes/No",
        s"Bot? ${if isBot then "Yes" else "No"}\nSystem? ${if resolved.isSystem then "Yes" else "No"}\nVerified? ${if verified then "Yes" else "No"}",
        true
      )
      .addField(":id: ID", userId, true)
    optStr(user, "discriminator").filter(d => !isNewStyleUsername(d)).foreach { disc =>
      embed.addField(":hash: Discriminator", s"#$disc", true)
    }
    if !user.isNull("accent_color") then
      embed.addField(":art: Accent color", f"#${intField(user, "accent_color") & 0xffffff}%06X", true)
    optObject(user, "avatar_decoration_data").foreach { deco =>
      optStr(deco, "sku_id").foreach(sku => embed.addField(":sparkles: Decoration", sku, true))
    }
    banner.foreach(u => embed.setImage(s"$u?size=4096"))
    embed.setThumbnail(resolved.getEffectiveAvatarUrl + "?size=4096")
    val badges = decodePublicFlags(publicFlags)
    if badges.nonEmpty then embed.addField(":label: Badges", badges, true)
    if isBot then
      embed.addField(
        ":new: Invite",
        s"[Click here](https://discord.com/oauth2/authorize?client_id=$userId&permissions=0&integration_type=0&scope=bot)",
        true
      )
    val isOwner = guild.exists(g => !g.isNull("owner_id") && snowflakeStr(g, "owner_id") == userId)
    member match
      case Some(m) => appendServerFields(embed, m, isOwner, guildId, userId, user)
      case None if event.isFromGuild =>
        Option(event.getGuild.getMember(resolved)).foreach(appendServerFieldsFromJda(embed, _, isOwner))
      case None => ()
    val buttons = scala.collection.mutable.ArrayBuffer(
      Button.link(globalAvatar + "?size=4096", "Avatar"),
      Button.link(s"https://discord.id/?prefill=$userId", "Discord.id")
    )
    serverAvatar.foreach(u => if u != globalAvatar then buttons += Button.link(u + "?size=4096", "Server avatar"))
    banner.foreach(b => buttons += Button.link(b + "?size=4096", "Banner"))
    event.getHook.editOriginalEmbeds(embed.build()).setComponents(ActionRow.of(buttons.toSeq*)).queue()

  private def appendServerFieldsFromJda(embed: EmbedBuilder, member: net.dv8tion.jda.api.entities.Member, isOwner: Boolean): Unit =
    val lines = scala.collection.mutable.ArrayBuffer[String]()
    Option(member.getNickname).foreach(n => lines += s"**Nickname:** $n")
    if isOwner then lines += "**Guild role:** Owner"
    Option(member.getTimeJoined).foreach { joined =>
      val sec = joined.toInstant.getEpochSecond
      val days = ChronoUnit.DAYS.between(joined.toInstant, Instant.now())
      lines += s"**Joined:** <t:$sec:R> (${days}d ago)"
    }
    Option(member.getTimeBoosted).foreach { boost =>
      lines += s"**Boosting since:** <t:${boost.toInstant.getEpochSecond}:R>"
    }
    Option(member.getTimeOutEnd).map(_.toInstant).filter(_.isAfter(Instant.now())).foreach { until =>
      lines += s"**Timed out until:** <t:${until.getEpochSecond}:R>"
    }
    Option(member.getVoiceState).foreach { vs =>
      val voice = Seq(
        if vs.isGuildMuted then Some("Server muted") else None,
        if vs.isGuildDeafened then Some("Server deafened") else None
      ).flatten
      if voice.nonEmpty then lines += s"**Voice:** ${voice.mkString(", ")}"
    }
    if lines.nonEmpty then embed.addField(":office: Server", lines.mkString("\n"), false)

  private def appendServerFields(
      embed: EmbedBuilder,
      member: DataObject,
      isOwner: Boolean,
      guildId: Option[String],
      userId: String,
      user: DataObject
  ): Unit =
    val lines = scala.collection.mutable.ArrayBuffer[String]()
    optStr(member, "nick").foreach(n => lines += s"**Nickname:** $n")
    if isOwner then lines += "**Guild role:** Owner"
    optStr(member, "joined_at").flatMap(parseApiInstant).foreach { joined =>
      val sec = joined.getEpochSecond
      val days = ChronoUnit.DAYS.between(joined, Instant.now())
      lines += s"**Joined:** <t:$sec:R> (${days}d ago)"
    }
    optStr(member, "premium_since").flatMap(parseApiInstant).foreach { boost =>
      lines += s"**Boosting since:** <t:${boost.getEpochSecond}:R>"
    }
    optStr(member, "communication_disabled_until").flatMap(parseApiInstant).foreach { until =>
      if until.isAfter(Instant.now()) then lines += s"**Timed out until:** <t:${until.getEpochSecond}:R>"
    }
    val voice = Seq(
      if safeBoolean(member, "mute") then Some("Server muted") else None,
      if safeBoolean(member, "deaf") then Some("Server deafened") else None
    ).flatten
    if voice.nonEmpty then lines += s"**Voice:** ${voice.mkString(", ")}"
    val mFlagsRaw = intField(member, "flags")
    val mFlags = decodeMemberFlags(mFlagsRaw)
    if mFlags.nonEmpty then lines += s"**Member flags:** $mFlags"
    val roles = member.getArray("roles")
    if roles != null && !roles.isEmpty then lines += s"**Roles:** ${roles.length()} roles"
    if lines.nonEmpty then embed.addField(":office: Server", lines.mkString("\n"), false)
    guildId.foreach { gid =>
      val serverAv = avatarUrl(userId, user, Some(gid), Some(member))
      val globalAv = avatarUrl(userId, user, None, None)
      if serverAv != globalAv then embed.addField(":bust_in_silhouette: Server avatar", s"[Open]($serverAv?size=4096)", true)
    }

  private def discordFetch(token: String, path: String): Option[DataObject] =
    try
      val resp = HttpJson.get(
        s"$ApiBase$path",
        headers = Map(
          "Authorization" -> s"Bot $token",
          "User-Agent" -> DiscordUserAgent
        )
      )
      if resp.statusCode() >= 300 then None
      else Some(DataObject.fromJson(resp.body()))
    catch case _: Throwable => None

  private def fetchApiUser(token: String, userId: String): Option[DataObject] =
    discordFetch(token, s"/users/$userId").filter { u =>
      !u.isNull("id") && (optStr(u, "username").isDefined || u.hasKey("username"))
    }

  private def resolveApiUser(token: String, user: User): DataObject =
    fetchApiUser(token, user.getId).getOrElse(userDataFromJda(user))

  private def userDataFromJda(user: User): DataObject =
    val data =
      DataObject
        .empty()
        .put("id", user.getId)
        .put("username", user.getName)
        .put("discriminator", user.getDiscriminator)
        .put("bot", user.isBot)
        .put("public_flags", user.getFlagsRaw)
    Option(user.getGlobalName).filter(_.nonEmpty).foreach(data.put("global_name", _))
    Option(user.getAvatarId).filter(_.nonEmpty).foreach(data.put("avatar", _))
    data

  private def snowflakeStr(o: DataObject, key: String): String =
    if o.isNull(key) then ""
    else
      o.get(key) match
        case s: String                    => s
        case n: java.lang.Number            => BigInt(n.longValue()).toString
        case other if other != null       => other.toString
        case _                            => BigInt(o.getUnsignedLong(key)).toString

  private def intField(o: DataObject, key: String, default: Int = 0): Int =
    if o.isNull(key) then default
    else
      try o.getInt(key)
      catch
        case _: Throwable => o.getLong(key).toInt

  private def snowflakeInstant(id: String): Instant =
    val ms = (BigInt(id) >> 22) + 1420070400000L
    Instant.ofEpochMilli(ms.toLong)

  private def displayTitle(user: DataObject, resolved: User): String =
    optStr(user, "global_name")
      .orElse(optStr(user, "username"))
      .getOrElse(Option(resolved.getGlobalName).getOrElse(resolved.getName))

  private def displayTagFromApi(user: DataObject, resolved: User): String =
    optStr(user, "username") match
      case Some(name) =>
        val disc = optStr(user, "discriminator").getOrElse("0")
        if isNewStyleUsername(disc) then s"@$name"
        else s"$name#$disc"
      case None => displayTag(resolved)

  private def safeBoolean(o: DataObject, key: String, default: Boolean = false): Boolean =
    if o.isNull(key) then default
    else
      try o.getBoolean(key)
      catch case _: Throwable => default

  private def optObject(o: DataObject, key: String): Option[DataObject] =
    if o.isNull(key) then None
    else
      try Some(o.getObject(key))
      catch case _: Throwable => None

  private def accentFromUser(user: DataObject): Option[Color] =
    if user.isNull("accent_color") then None
    else Some(Color(intField(user, "accent_color")))

  private def avatarUrl(
      userId: String,
      user: DataObject,
      guildId: Option[String],
      member: Option[DataObject]
  ): String =
    val memberHash = member.flatMap(m => optStr(m, "avatar"))
    memberHash.zip(guildId) match
      case Some((hash, gid)) =>
        val ext = if hash.startsWith("a_") then "gif" else "png"
        s"https://cdn.discordapp.com/guilds/$gid/users/$userId/avatars/$hash.$ext"
      case None =>
        optStr(user, "avatar") match
          case Some(hash) =>
            val ext = if hash.startsWith("a_") then "gif" else "png"
            s"https://cdn.discordapp.com/avatars/$userId/$hash.$ext"
          case None =>
            val index = ((BigInt(userId) >> 22) % 6).toInt
            s"https://cdn.discordapp.com/embed/avatars/$index.png"

  private def decorationWebpUrl(preset: String, size: Int): String =
    s"https://cdn.discordapp.com/avatar-decoration-presets/$preset.webp?size=$size&animated=true"

  private def bannerUrl(userId: String, user: DataObject): Option[String] =
    optStr(user, "banner").map { hash =>
      val ext = if hash.startsWith("a_") then "gif" else "png"
      s"https://cdn.discordapp.com/banners/$userId/$hash.$ext"
    }

  private def decodePublicFlags(raw: Int): String =
    UserFlag.getFlags(raw).asScala.map(_.getName).toSeq.sorted.mkString(", ")

  private def decodeMemberFlags(flags: Int): String =
    MemberFlags.filter((bit, _) => (flags & bit) == bit).map(_._2).mkString(", ")

  private def parseApiInstant(value: String): Option[Instant] =
    try Some(Instant.parse(value))
    catch case _: Throwable => None

  private def decoration(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    val resolved = targetUser(event)
    val userId = resolved.getId
    event.deferReply().queue(
      _ =>
        val data = resolveApiUser(ctx.config.token, resolved)
        val asset =
          if data.isNull("avatar_decoration_data") then None
          else optStr(data.getObject("avatar_decoration_data"), "asset")
        asset match
              case None =>
                val msg =
                  if userId == event.getUser.getId then "You don't have an avatar decoration"
                  else "This user doesn't have an avatar decoration"
                event.getHook.editOriginalEmbeds(red(s"$msg :no_entry:")).queue()
              case Some(preset) =>
                val decoRender = decorationWebpUrl(preset, 4096)
                def decoUrl(size: Int) = decorationWebpUrl(preset, size)
                val thumb = avatarUrl(userId, data, None, None)
                val embed = EmbedBuilder()
                  .setColor(accentFromUser(data).getOrElse(ExerinityCorpus.Accent))
                  .setAuthor(displayTagFromApi(data, resolved), thumb)
                  .setFooter("Open in browser as:")
                  .setImage(decoRender)
                  .build()
                val row = ActionRow.of(
                  Button.link(decoRender, "Open"),
                  Button.link(decoUrl(1024), "Medium sized"),
                  Button.link(decoUrl(16), "Smallest size")
                )
                event.getHook.editOriginalEmbeds(embed).setComponents(row).queue()
      ,
      _.printStackTrace()
    )

  private def ageString(created: Instant): String =
    val start = created.atZone(java.time.ZoneOffset.UTC)
    val now = java.time.ZonedDateTime.now(java.time.ZoneOffset.UTC)
    val years = ChronoUnit.YEARS.between(start, now)
    val months = ChronoUnit.MONTHS.between(start, now) % 12
    val days = ChronoUnit.DAYS.between(start, now)
    val hours = ChronoUnit.HOURS.between(start, now) % 24
    val minutes = ChronoUnit.MINUTES.between(start, now) % 60
    val seconds = ChronoUnit.SECONDS.between(start, now) % 60
    s"$years years, $months months, $days days, $hours hours, $minutes minutes, $seconds seconds"

  private def optStr(o: DataObject, key: String): Option[String] =
    if o.isNull(key) then None
    else Option(o.getString(key, null)).filter(_.nonEmpty)

  private def red(text: String) = EmbedBuilder().setColor(Color.RED).setDescription(text).build()
