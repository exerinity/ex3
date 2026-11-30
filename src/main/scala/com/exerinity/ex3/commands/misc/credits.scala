package com.exerinity.ex3.commands.misc

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.build.Commands

object CreditsCommand extends SlashCommand:

  def name: String = "credits"

  def data = Commands.slash(name, "🟥 MISC: list of APIs used and other info")

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    val description =
      """## API sources
        |**/beamng** uses a custom API by me, but all data is aggregated from [**here**](https://documentation.beamng.com/official_content/vehicles/).
        |**/country** uses [**REST Countries**](https://restcountries.com/).
        |**/ip** uses **https://ipwho.is/**.
        |**/minecraft** uses the [**official Mojang API**](https://api.mojang.com) for data and [**Crafatar**](https://crafatar.com) for renders.
        |**/news** uses [**News API**](https://newsapi.org/).
        |**/number** and **/random-screenshot** use [**Abstract API**](https://abstractapi.com/).
        |**/payday** uses the official [**FBI files**](https://fbi.paydaythegame.com/).
        |**/unsplash** obviously uses [**Unsplash**](https://unsplash.com/).
**/weather** uses [**OpenWeatherMap**](https://openweathermap.org/).
        |**/github** uses the [**official GitHub API**](https://api.github.com).
        |**/translate** uses Cloudflare Workers AI (gpt-oss-120b).
        |**/animal** and **/lyrics** uses [**Some Random API**](https://some-random-api.com/).
        |**/dadjoke** uses [**icanhazdadjoke**](https://icanhazdadjoke.com).
        |**/dictionary** uses [**Dictionary API**](https://dictionaryapi.dev/).
        |**/exchange** uses [**Exchange Rates API**](https://exchangeratesapi.io/), but all calculations are done locally.
        |**/hn** uses the official Hacker News API.
        |
        |Anything not listed here would probably either be a web scraper, or the official API.
        |## Hosting
        |The bot is currently hosted on [**OVH**](https://www.ovhcloud.com/).
        |Previously hosted by [**DigitalOcean**](https://digitalocean.com), [**LuckUnstoppable7**](https://luckunstoppable7.com), and [**Chaotic Destiny**](https://chaoticdestiny.host).
        |## Ideas / inspiration / whatever
        |**/roast-music-taste** was inspired by [**.fmbot**](https://fmbot.xyz), but I dialed it up to 11.
        |
        |The bot runs on **JDA** on the JVM.""".stripMargin

    val embed = EmbedBuilder().setColor(ExerinityCorpus.Accent).setTitle("Credits").setDescription(description).build()
    event.replyEmbeds(embed).setEphemeral(true).queue()
