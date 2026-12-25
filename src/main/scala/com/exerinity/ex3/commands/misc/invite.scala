package com.exerinity.ex3.commands.misc

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.{ExerinityCorpus, LinkCorpus}
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.build.Commands

object InviteCommand extends SlashCommand:

  def name: String = "invite"

  def data = Commands.slash(name, "🟥 MISC: authorize the bot")

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    val link = LinkCorpus.invite(event.getJDA.getSelfUser.getId)
    val embed = EmbedBuilder()
      .setColor(ExerinityCorpus.Accent)
      .setDescription(
        s"[**Click here to invite/authorize ex3**]($link)\n\n" +
          "Shortcut: https://exerinity.com/invite\n\n" +
          s"[Visit my website](${LinkCorpus.Website})"
      )
      .build()
    event.replyEmbeds(embed).setEphemeral(true).queue()
