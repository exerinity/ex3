package com.exerinity.ex3.commands.misc

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.discord.BotStats
import com.exerinity.ex3.corpus.{CommandCorpus, LinkCorpus}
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
    val up = BotStats.uptimeSentence(ctx.botUptimeMs)
    val totalExec = BotStats.formatCount(ctx.execCounter.total)
    val guilds = BotStats.formatCount(jda.getGuilds.size())
    val members = BotStats.formatCount(BotStats.member_count(jda))
    val channels = BotStats.formatCount(jda.getTextChannels.asScala.size + jda.getVoiceChannels.asScala.size)

    val jdaVer = net.dv8tion.jda.api.JDAInfo.VERSION
    val jvmVer = sys.props.getOrElse("java.version", "?")
    val javaVer = Runtime.version.feature
    val scalaVer = BotStats.scalaVersion
    val commandCount = CommandCorpus.totalRegistered

    val description =
      s"[**ex3**](${LinkCorpus.Website}) is a multi-functional bot created by [**exerinity**](https://exerinity.com), " +
        s"and running on **JDA** v$jdaVer, **JVM** v$jvmVer, **Java** v$javaVer and **Scala** v$scalaVer, " +
        s"and has no focus on a category of functionality; and instead has $commandCount varied commands!\n\n" +
        s"ex3 was created **mid-2021** and has been online for $up.\n\n" +
        s"→ $totalExec commands have been executed since tracking began\n" +
        s"→ A total of $guilds servers are using the bot with $members members and $channels channels\n" +
        s"→ To get more system stats, run `/stats`!\n\n" +
        s"[Check this for more info!](${LinkCorpus.Website}/about)"

    val creditsField =
      """* Thanks to [**OVH**](https://www.ovhcloud.com/) for hosting the bot!
        |* Thanks to [**DigitalOcean**](https://digitalocean.com), [**LuckUnstoppable7**](https://luckunstoppable7.com), and [**Chaotic Destiny**](https://chaoticdestiny.host) for hosting in the past!
        |For a full list of credits run `/credits`!
        |""".stripMargin

    val embed = EmbedBuilder()
      .setColor(ExerinityCorpus.Accent)
      .setTitle("ex3")
      .setUrl(LinkCorpus.Website)
      .setThumbnail(self.getEffectiveAvatarUrl)
      .setDescription(description)
      .addField("Credits", creditsField, false)
      .build()

    val row1 = ActionRow.of(
      Button.link(LinkCorpus.invite(self.getId), "Add ex3"),
      Button.link(LinkCorpus.Website, "Website"),
      Button.link(LinkCorpus.CommandsList, "Commands list")
    )

    event.replyEmbeds(embed).addComponents(row1).queue()
