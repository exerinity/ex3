package com.exerinity.ex3.commands.tools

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
import java.time.Instant
import java.time.ZoneOffset
import java.time.format.DateTimeFormatter

object WhoisCommand extends SlashCommand:

  private val UserAgent = "ex3-by-exerinity: ex3.exerinity.com"

  def name: String = "whois"

  def data =
    Commands
      .slash(name, "🟩 TOOLS: perform a WHOIS on a domain")
      .addOptions(OptionData(OptionType.STRING, "domain", "domain to query", true))

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    val domain = normalizeDomain(event.getOption("domain").getAsString)
    val encoded = URLEncoder.encode(domain, StandardCharsets.UTF_8)
    event.deferReply().queue(
      _ =>
        try lookup(event, domain, encoded)
        catch
          case _: Throwable =>
            event.getHook.editOriginalEmbeds(errorEmbed("RDAP request failed :x:")).queue()
      ,
      _.printStackTrace()
    )

  private def lookup(event: SlashCommandInteractionEvent, domain: String, encoded: String): Unit =
    val resp =
      HttpJson.get(s"https://rdap.org/domain/$encoded", headers = Map("User-Agent" -> UserAgent))
    resp.statusCode() match
      case 404 =>
        event.getHook
          .editOriginalEmbeds(
            EmbedBuilder()
              .setTitle(domain)
              .setColor(ExerinityCorpus.Accent)
              .setDescription("No WHOIS data found for this domain")
              .build()
          )
          .queue()
      case code if code >= 300 =>
        event.getHook.editOriginalEmbeds(errorEmbed("RDAP request failed :x:")).queue()
      case 200 =>
        val data = DataObject.fromJson(resp.body())
        replyFromRdap(event, domain, data)
      case _ =>
        event.getHook.editOriginalEmbeds(errorEmbed("RDAP request failed :x:")).queue()

  private def replyFromRdap(
      event: SlashCommandInteractionEvent,
      queried: String,
      data: DataObject
  ): Unit =
    val ldhName = Option(data.getString("ldhName", "")).filter(_.nonEmpty).getOrElse(queried)
    val fields = scala.collection.mutable.ArrayBuffer[(String, String)]()
    fields += ("Domain name" -> ldhName)
    registrarName(data).foreach(n => fields += ("Registrar" -> n))
    eventDate(data, "registration").foreach(v => fields += ("Creation date" -> v))
    eventDate(data, "expiration").foreach(v => fields += ("Expiration date" -> v))
    eventDate(data, "last changed").foreach(v => fields += ("Updated date" -> v))
    nameservers(data).foreach(v => fields += ("Nameserver" -> v))
    dnssec(data).foreach(v => fields += ("DNSSEC" -> v))
    statuses(data).foreach(v => fields += ("Status" -> v))

    val embed = EmbedBuilder().setTitle(queried).setColor(ExerinityCorpus.Accent).setUrl(s"http://${ldhName.toLowerCase}")
    if fields.size <= 1 then embed.setDescription("No WHOIS data found for this domain")
    else fields.foreach { case (k, v) => embed.addField(k, v, false) }
    event.getHook.editOriginalEmbeds(embed.build()).queue()

  private def normalizeDomain(raw: String): String =
    raw
      .trim
      .stripPrefix("https://")
      .stripPrefix("http://")
      .takeWhile(c => c != '/' && c != '?' && c != '#')
      .stripSuffix(".")
      .toLowerCase

  private def entities(data: DataObject): Seq[DataObject] =
    if data.isNull("entities") then Seq.empty
    else
      val arr = data.getArray("entities")
      (0 until arr.length()).map(i => arr.getObject(i))

  private def hasRole(entity: DataObject, role: String): Boolean =
    if entity.isNull("roles") then false
    else
      val roles = entity.getArray("roles")
      (0 until roles.length()).exists(i => roles.getString(i) == role)

  private def registrarName(data: DataObject): Option[String] =
    entities(data).find(hasRole(_, "registrar")).flatMap(vcardFn)

  private def vcardFn(entity: DataObject): Option[String] =
    if entity.isNull("vcardArray") then None
    else
      val vcard = entity.getArray("vcardArray")
      if vcard.length() < 2 then None
      else
        val props = vcard.getArray(1)
        (0 until props.length()).flatMap { i =>
          val row = props.getArray(i)
          if row.length() >= 4 && row.getString(0) == "fn" then Option(row.getString(3)).filter(_.nonEmpty)
          else None
        }.headOption

  private def eventDate(data: DataObject, action: String): Option[String] =
    if data.isNull("events") then None
    else
      val events = data.getArray("events")
      (0 until events.length()).flatMap { i =>
        val ev = events.getObject(i)
        if ev.getString("eventAction", "") == action then formatDate(ev.getString("eventDate", ""))
        else None
      }.headOption

  private def nameservers(data: DataObject): Option[String] =
    if data.isNull("nameservers") then None
    else
      val ns = data.getArray("nameservers")
      val names =
        (0 until ns.length()).flatMap { i =>
          Option(ns.getObject(i).getString("ldhName", "")).filter(_.nonEmpty)
        }
      if names.isEmpty then None else Some(names.mkString(", "))

  private def dnssec(data: DataObject): Option[String] =
    if data.isNull("secureDNS") then None
    else
      val signed = data.getObject("secureDNS").getBoolean("delegationSigned", false)
      Some(if signed then "signed" else "unsigned")

  private def statuses(data: DataObject): Option[String] =
    if data.isNull("status") then None
    else
      val st = data.getArray("status")
      val vals = (0 until st.length()).map(i => st.getString(i)).filter(_.nonEmpty)
      if vals.isEmpty then None else Some(vals.mkString(", "))

  private def errorEmbed(description: String) =
    EmbedBuilder().setColor(Color.RED).setDescription(description).build()

  private def formatDate(value: String): Option[String] =
    Option(value).filter(_.nonEmpty).flatMap { raw =>
      try
        val instant = Instant.parse(raw)
        Some(DateTimeFormatter.RFC_1123_DATE_TIME.format(instant.atOffset(ZoneOffset.UTC)))
      catch
        case _: Throwable => None
    }
