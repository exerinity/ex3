package com.exerinity.ex3.commands.misc

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.discord.BotStats
import com.exerinity.ex3.corpus.CommandCorpus
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.build.Commands
import net.dv8tion.jda.api.interactions.components.ActionRow
import net.dv8tion.jda.api.interactions.components.buttons.Button

import scala.jdk.CollectionConverters.*

object AboutCommand extends SlashCommand:

  def name: String = "about"

  def data = Commands.slash(name, "🟥 MISC: about the bot and project")

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    val jda = event.getJDA
    val self = jda.getSelfUser
    val clientId = self.getId
    val up = BotStats.uptimeSentence(ctx.botUptimeMs)
    val totalExec = BotStats.formatCount(ctx.execCounter.total)
    val guilds = BotStats.formatCount(jda.getGuilds.size())
    val users = BotStats.formatCount(jda.getUsers.size)
    val channels = BotStats.formatCount(jda.getTextChannels.asScala.size + jda.getVoiceChannels.asScala.size)

    val jdaVer = net.dv8tion.jda.api.JDAInfo.VERSION
    val jvmVer = sys.props.getOrElse("java.version", "?")
    val scalaVer = BotStats.scalaVersion
    val commandCount = CommandCorpus.totalRegistered

    val description =
      s"[**ex3**](https://exerinity.com/ex3) is a multi-functional bot created by [**exerinity**](https://exerinity.com), " +
        s"and running on **JDA** v$jdaVer, **JVM** v$jvmVer and **Scala** v$scalaVer, " +
        s"and has no focus on a category of functionality; and instead has $commandCount varied commands!\n\n" +
        s"The bot was created **mid-2021**!\n\nThe bot has been online for $up.\n\n" +
        s"→ $totalExec commands have been executed since tracking began\n" +
        s"→ A total of $guilds servers are using the bot with $users users and $channels channels cached\n" +
        s"→ To get more system stats, run `/stats`!\n\n" +
        "[Check this for more info!](https://exerinity.com/ex3/about)"

    val creditsField =
      """* Thanks to [**OVH**](https://www.ovhcloud.com/) for hosting the bot!
        |* Thanks to [**DigitalOcean**](https://digitalocean.com), [**LuckUnstoppable7**](https://luckunstoppable7.com), and [**Chaotic Destiny**](https://chaoticdestiny.host) for hosting in the past!
        |For a full list of credits run `/credits`!
        |""".stripMargin

    val embed = EmbedBuilder()
      .setColor(ExerinityCorpus.Accent)
      .setTitle("ex3")
      .setUrl("https://exerinity.com/ex3")
      .setThumbnail(self.getEffectiveAvatarUrl)
      .setDescription(description)
      .addField("Credits", creditsField, false)
      .build()

    val row1 = ActionRow.of(
      Button.link(s"https://discord.com/oauth2/authorize?client_id=$clientId", "Add me to a server or your apps"),
      Button.link("https://exerinity.com/ex3", "Website"),
      Button.link("https://exerinity.com/ex3/commands", "Commands list")
    )

    event.replyEmbeds(embed).setEphemeral(true).addComponents(row1).queue()
