package com.exerinity.ex3.commands.tools

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.services.HttpJson
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}
import net.dv8tion.jda.api.utils.data.DataObject

import java.awt.Color

object MastodonCommand extends SlashCommand:

  def name: String = "mastodon"

  def data =
    Commands
      .slash(name, "🟩 TOOLS: get info on a mastodon instance")
      .addOptions(
        OptionData(OptionType.STRING, "instance", "the mastodon instance hostname (e.g., mastodon.social)", true)
      )

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    event.deferReply().queue(
      _ =>
        val instance = event.getOption("instance").getAsString.toLowerCase.trim
        val hostRegex = """^([a-z0-9-]+\.)+[a-z]{2,}$""".r
        if hostRegex.findFirstIn(instance).isEmpty then
          event.getHook
            .editOriginalEmbeds(red("Invalid instance hostname provided :no_entry:"))
            .queue()
        else
          try
            val resp = HttpJson.get(s"https://$instance/api/v1/instance")
            if resp.statusCode() >= 300 then throw new RuntimeException(resp.body())
            val data = DataObject.fromJson(resp.body())
            val stats = data.getObject("stats")
            val embed = EmbedBuilder()
              .setTitle(Option(data.getString("title", null)).getOrElse(instance))
              .setUrl(s"https://$instance")
              .setDescription(
                stripHtml(Option(data.getString("short_description", null)).getOrElse("")).take(250)
              )
              .setColor(ExerinityCorpus.Accent)
            embed.addField("Domain", Option(data.getString("uri", null)).getOrElse(instance), true)
            embed.addField("Version", Option(data.getString("version", null)).getOrElse("Unknown"), true)
            embed.addField(
              "Users",
              if stats != null then stats.getInt("user_count", 0).toString else "N/A",
              true
            )
            embed.addField(
              "Statuses",
              if stats != null then stats.getInt("status_count", 0).toString else "N/A",
              true
            )
            embed.addField(
              "Connected Domains",
              if stats != null then stats.getInt("domain_count", 0).toString else "N/A",
              true
            )
            embed.addField("Contact Email", Option(data.getString("email", null)).getOrElse("N/A"), true)
            val contact = data.getObject("contact_account")
            val admin =
              if contact != null && contact.getString("username", "").nonEmpty then
                s"@${contact.getString("username")}@$instance"
              else "N/A"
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
            val rules = data.getArray("rules")
            if rules != null && !rules.isEmpty then
              val list = (0 until Math.min(5, rules.length()))
                .map(i => s"- ${rules.getObject(i).getString("text", "")}")
                .mkString("\n")
              embed.addField("Rules", if list.nonEmpty then list else "None listed, go wild", false)
            val thumb = data.getString("thumbnail", "")
            if thumb.nonEmpty then embed.setThumbnail(thumb)
            event.getHook.editOriginalEmbeds(embed.build()).queue()
          catch
            case e: Throwable =>
              val msg = e.getMessage
              if msg != null && (msg.contains("not found") || msg.contains("bad request")) then
                event.getHook
                  .editOriginalEmbeds(red("This doesn't seem to be a Mastodon instance"))
                  .queue()
              else event.getHook.editOriginal(msg).queue()
      ,
      _.printStackTrace()
    )

  private def stripHtml(html: String): String =
    html.replaceAll("<[^>]+>", "").replaceAll("&[^;]+;", "")

  private def red(text: String) = EmbedBuilder().setColor(Color.RED).setDescription(text).build()
