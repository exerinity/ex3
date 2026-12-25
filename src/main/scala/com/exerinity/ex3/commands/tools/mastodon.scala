package com.exerinity.ex3.commands.tools

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.corpus.ReplyCorpus.{defer, fail}
import com.exerinity.ex3.services.{HttpJson, Json}
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}
import net.dv8tion.jda.api.utils.data.DataObject

object MastodonCommand extends SlashCommand:

  def name: String = "mastodon"

  def data =
    Commands
      .slash(name, "🟩 TOOLS: get info on a mastodon instance")
      .addOptions(
        OptionData(OptionType.STRING, "instance", "the mastodon instance hostname (e.g., mastodon.social)", true)
      )

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    defer(event, ctx) {
      val instance = event.getOption("instance").getAsString.toLowerCase.trim
      val hostRegex = """^([a-z0-9-]+\.)+[a-z]{2,}$""".r
      if hostRegex.findFirstIn(instance).isEmpty then fail(event, "Invalid instance hostname provided :no_entry:")
      else
        try lookup(event, instance)
        catch
          case e: Throwable =>
            val msg = e.getMessage
            if msg != null && (msg.contains("not found") || msg.contains("bad request")) then
              fail(event, "This doesn't seem to be a Mastodon instance")
            else event.getHook.editOriginal(msg).queue()
    }

  private def lookup(event: SlashCommandInteractionEvent, instance: String): Unit =
    val resp = HttpJson.get(s"https://$instance/api/v1/instance")
    if resp.statusCode() >= 300 then throw new RuntimeException(resp.body())
    val data = DataObject.fromJson(resp.body())
    val stats = Json.opt_object(data, "stats")
    def stat(key: String): String = stats.map(_.getInt(key, 0).toString).getOrElse("N/A")
    val embed = EmbedBuilder()
      .setTitle(Json.opt_string(data, "title").getOrElse(instance))
      .setUrl(s"https://$instance")
      .setDescription(stripHtml(Json.opt_string(data, "short_description").getOrElse("")).take(250))
      .setColor(ExerinityCorpus.Accent)
    embed.addField("Domain", Json.opt_string(data, "uri").getOrElse(instance), true)
    embed.addField("Version", Json.opt_string(data, "version").getOrElse("Unknown"), true)
    embed.addField("Users", stat("user_count"), true)
    embed.addField("Statuses", stat("status_count"), true)
    embed.addField("Connected Domains", stat("domain_count"), true)
    embed.addField("Contact Email", Json.opt_string(data, "email").getOrElse("N/A"), true)
    val admin =
      Json.opt_object(data, "contact_account")
        .flatMap(Json.opt_string(_, "username"))
        .map(username => s"@$username@$instance")
        .getOrElse("N/A")
    embed.addField("Admin Account", admin, true)
    embed.addField(
      "Registrations",
      if data.getBoolean("registrations", false) then "Open" else "Closed",
      true
    )
    embed.addField(
      "Approval Required",
      if data.getBoolean("approval_required", false) then "Yes" else "No",
      true
    )
    val rules = Json.objects(data, "rules").take(5)
    if rules.nonEmpty then
      embed.addField("Rules", rules.map(r => s"- ${r.getString("text", "")}").mkString("\n"), false)
    val thumb = data.getString("thumbnail", "")
    if thumb.nonEmpty then embed.setThumbnail(thumb)
    event.getHook.editOriginalEmbeds(embed.build()).queue()

  private def stripHtml(html: String): String =
    html.replaceAll("<[^>]+>", "").replaceAll("&[^;]+;", "")
