package com.exerinity.ex3.commands.tools

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.corpus.ReplyCorpus.{defer, fail}
import com.exerinity.ex3.services.{HttpJson, Json, UrlCodec}
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData, SubcommandData}
import net.dv8tion.jda.api.utils.data.DataObject

object GithubCommand extends SlashCommand:

  private val NotFound = "Not found"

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
    defer(event, ctx, NotFound) {
      event.getSubcommandName match
        case "repo" => repo(event)
        case "user" => user(event)
        case _      => ()
    }

  private def repo(event: SlashCommandInteractionEvent): Unit =
    val encOwner = UrlCodec.encode(event.getOption("user").getAsString)
    val encRepo = UrlCodec.encode(event.getOption("name").getAsString)
    val data = DataObject.fromJson(HttpJson.get(s"https://api.github.com/repos/$encOwner/$encRepo").body())
    if data.getBoolean("private", false) then fail(event, "This repository is private")
    else if !data.isNull("status") then fail(event, NotFound)
    else
      val ownerObj = data.getObject("owner")
      val embed = EmbedBuilder()
        .setTitle(data.getString("name", ""))
        .setColor(ExerinityCorpus.Accent)
        .setAuthor(
          ownerObj.getString("login", ""),
          ownerObj.getString("html_url", ""),
          ownerObj.getString("avatar_url", "")
        )
        .setDescription(Json.opt_string(data, "description").getOrElse(""))
        .setUrl(data.getString("html_url", ""))
      embed.addField("Language", Json.opt_string(data, "language").getOrElse("Unknown"), true)
      embed.addField("Fork", data.getBoolean("fork", false).toString, true)
      embed.addField("Forks", data.getInt("forks_count", 0).toString, true)
      embed.addField("Created", data.getString("created_at", "Unknown"), true)
      embed.addField("Updated", data.getString("updated_at", "Unknown"), true)
      embed.addField("Homepage", Json.opt_string(data, "homepage").getOrElse("None"), true)
      embed.addField(
        "Has",
        s"Issues? ${data.getBoolean("has_issues", false)}\nProjects? ${data.getBoolean("has_projects", false)}\nDownloads? ${data.getBoolean("has_downloads", false)}\nWiki? ${data.getBoolean("has_wiki", false)}\nPages? ${data.getBoolean("has_pages", false)}",
        false
      )
      event.getHook.editOriginalEmbeds(embed.build()).queue()

  private def user(event: SlashCommandInteractionEvent): Unit =
    val username = event.getOption("username").getAsString
    val data = DataObject.fromJson(HttpJson.get(s"https://api.github.com/users/${UrlCodec.encode(username)}").body())
    if !data.isNull("status") then fail(event, NotFound)
    else
      val embed = EmbedBuilder()
        .setTitle(data.getString("login", ""))
        .setColor(ExerinityCorpus.Accent)
        .setAuthor(Json.opt_string(data, "name").getOrElse(username))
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
      Json.opt_string(data, "bio").foreach(embed.setDescription(_))
      Json.opt_string(data, "company").foreach(c => embed.addField("Company", c, true))
      Json.opt_string(data, "location").foreach(l => embed.addField("Location", l, true))
      Json.opt_string(data, "twitter_username").foreach { t =>
        embed.addField("Twitter", s"[$t](https://twitter.com/$t)", true)
      }
      Json.opt_string(data, "blog").foreach(b => embed.addField("Website", b, false))
      Json.opt_string(data, "created_at").foreach(c => embed.addField("Created", c, true))
      Json.opt_string(data, "updated_at").foreach(u => embed.addField("Updated", u, true))
      Json.opt_string(data, "type").foreach(t => embed.addField("Type", t, true))
      event.getHook.editOriginalEmbeds(embed.build()).queue()
