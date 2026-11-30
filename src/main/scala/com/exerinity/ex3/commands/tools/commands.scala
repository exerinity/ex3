package com.exerinity.ex3.commands.tools

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.corpus.CommandCorpus
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.build.{Commands, SubcommandData}
import net.dv8tion.jda.api.utils.FileUpload
import net.dv8tion.jda.api.utils.data.DataArray

import java.nio.charset.StandardCharsets

object CommandsCommand extends SlashCommand:

  def name: String = "commands"

  def data =
    Commands
      .slash(name, "🟩 TOOLS: commands thing")
      .addSubcommands(
        new SubcommandData("raw", "🟩 TOOLS: get the raw JSON of all commands"),
        new SubcommandData("list", "🟩 TOOLS: get a list of commands")
      )

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    event.getSubcommandName match
      case "raw" =>
        val payload = DataArray.empty()
        CommandCorpus.slashCommands.foreach(cmd => payload.add(cmd.data.toData()))
        val bytes = new String(payload.toJson, StandardCharsets.UTF_8).getBytes(StandardCharsets.UTF_8)
        val file = FileUpload.fromData(bytes, "cmds.json")
        event.replyFiles(file).queue()
      case "list" =>
        val body = CommandCorpus.slashCommands
          .map(cmd => s"${cmd.name} - ${cmd.data.getDescription}")
          .mkString("\n\n")
        val text =
          s"You can see a more detailed list here: **https://exerinity.com/ex3/commands**```$body```"
        val embed = EmbedBuilder()
          .setColor(ExerinityCorpus.Accent)
          .setDescription(text)
          .setFooter("Total command files: " + CommandCorpus.slashCommands.size)
          .build()
        event.replyEmbeds(embed).setEphemeral(true).queue()
      case _ => ()
