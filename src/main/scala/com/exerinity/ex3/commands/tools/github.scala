package com.exerinity.ex3.commands.tools

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.services.HttpJson
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData, SubcommandData}
import net.dv8tion.jda.api.utils.data.DataObject

import java.awt.Color
import java.net.URLEncoder
import java.nio.charset.StandardCharsets

object GithubCommand extends SlashCommand:

  def name: String = "github"

  def data =
    Commands
      .slash(name, "🟩 TOOLS: search GitHub")
      .addSubcommands(
        new SubcommandData("repo", "🟩 TOOLS: get info on a GitHub repository")
          .addOptions(
            OptionData(OptionType.STRING, "user", "owner", true),
            OptionData(OptionType.STRING, "name", "the repo's name", true)
          ),
        new SubcommandData("user", "🟩 TOOLS: get info on a GitHub user").addOptions(
          OptionData(OptionType.STRING, "username", "username", true)
        )
      )

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    event.deferReply().queue(
      _ =>
        event.getSubcommandName match
          case "repo" => repo(event)
          case "user" => user(event)
          case _      => ()
      ,
      _.printStackTrace()
    )

  private def repo(event: SlashCommandInteractionEvent): Unit =
    val owner = event.getOption("user").getAsString
    val repoName = event.getOption("name").getAsString
    val encOwner = URLEncoder.encode(owner, StandardCharsets.UTF_8)
    val encRepo = URLEncoder.encode(repoName, StandardCharsets.UTF_8)
    try
      val data = DataObject.fromJson(HttpJson.get(s"https://api.github.com/repos/$encOwner/$encRepo").body())
      if !data.isNull("status") || data.getBoolean("private", false) then
        val msg = if data.getBoolean("private", false) then "This repository is private" else "Not found"
        event.getHook.editOriginalEmbeds(red(msg)).queue()
      else
        val ownerObj = data.getObject("owner")
        val embed = EmbedBuilder()
          .setTitle(data.getString("name", ""))
          .setColor(ExerinityCorpus.Accent)
          .setAuthor(
            ownerObj.getString("login", ""),
            ownerObj.getString("avatar_url", ""),
            ownerObj.getString("html_url", "")
          )
          .setDescription(Option(data.getString("description", null)).getOrElse(""))
          .setUrl(data.getString("html_url", ""))
        embed.addField("Language", Option(data.getString("language", null)).getOrElse("Unknown"), true)
        embed.addField("Fork", data.getBoolean("fork", false).toString, true)
        embed.addField("Forks", data.getInt("forks_count", 0).toString, true)
        embed.addField("Created", data.getString("created_at", "Unknown"), true)
        embed.addField("Updated", data.getString("updated_at", "Unknown"), true)
        embed.addField("Homepage", Option(data.getString("homepage", null)).getOrElse("None"), true)
        embed.addField(
          "Has",
          s"Issues? ${data.getBoolean("has_issues", false)}\nProjects? ${data.getBoolean("has_projects", false)}\nDownloads? ${data.getBoolean("has_downloads", false)}\nWiki? ${data.getBoolean("has_wiki", false)}\nPages? ${data.getBoolean("has_pages", false)}",
          false
        )
        event.getHook.editOriginalEmbeds(embed.build()).queue()
    catch case _: Throwable => event.getHook.editOriginalEmbeds(red("Not found")).queue()

  private def user(event: SlashCommandInteractionEvent): Unit =
    val username = event.getOption("username").getAsString
    val enc = URLEncoder.encode(username, StandardCharsets.UTF_8)
    try
      val data = DataObject.fromJson(HttpJson.get(s"https://api.github.com/users/$enc").body())
      if !data.isNull("status") then event.getHook.editOriginalEmbeds(red("Not found")).queue()
      else
        val embed = EmbedBuilder()
          .setTitle(data.getString("login", ""))
          .setColor(ExerinityCorpus.Accent)
          .setAuthor(Option(data.getString("name", null)).getOrElse(username))
          .setUrl(data.getString("html_url", ""))
          .addField("ID:", data.getString("id", ""), true)
          .setThumbnail(data.getString("avatar_url", ""))
        val following = data.getInt("following", 0)
        val followers = data.getInt("followers", 0)
        val repos = data.getInt("public_repos", 0)
        val gists = data.getInt("public_gists", 0)
        val login = data.getString("login", username)
        embed.addField(
          "Important Numbers",
          s"**Following:** $following\n**Followers:** $followers\n**Repositories:** $repos\n[**Gists**](https://gist.github.com/): [$gists](https://gist.github.com/$login)",
          false
        )
        Option(data.getString("bio", null)).filter(_.nonEmpty).foreach(embed.setDescription(_))
        Option(data.getString("company", null)).filter(_.nonEmpty).foreach(c => embed.addField("Company", c, true))
        Option(data.getString("location", null)).filter(_.nonEmpty).foreach(l => embed.addField("Location", l, true))
        Option(data.getString("twitter_username", null)).filter(_.nonEmpty).foreach { t =>
          embed.addField("Twitter", s"[$t](https://twitter.com/$t)", true)
        }
        Option(data.getString("blog", null)).filter(_.nonEmpty).foreach(b => embed.addField("Website", b, false))
        Option(data.getString("created_at", null)).foreach(c => embed.addField("Created", c, true))
        Option(data.getString("updated_at", null)).foreach(u => embed.addField("Updated", u, true))
        Option(data.getString("type", null)).foreach(t => embed.addField("Type", t, true))
        event.getHook.editOriginalEmbeds(embed.build()).queue()
    catch case _: Throwable => event.getHook.editOriginalEmbeds(red("Not found")).queue()

  private def red(text: String) = EmbedBuilder().setColor(Color.RED).setDescription(text).build()
