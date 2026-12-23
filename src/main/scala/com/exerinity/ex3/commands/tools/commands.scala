package com.exerinity.ex3.commands.tools

import com.exerinity.ex3.commands.{CommandCategory, SlashCommand}
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.corpus.CommandCorpus
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.entities.MessageEmbed
import net.dv8tion.jda.api.entities.emoji.Emoji
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.events.interaction.component.{
  ButtonInteractionEvent,
  GenericComponentInteractionCreateEvent,
  StringSelectInteractionEvent
}
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData, SubcommandData}
import net.dv8tion.jda.api.interactions.components.ActionRow
import net.dv8tion.jda.api.interactions.components.buttons.Button
import net.dv8tion.jda.api.interactions.components.selections.StringSelectMenu
import net.dv8tion.jda.api.utils.FileUpload
import net.dv8tion.jda.api.utils.data.DataArray

import java.awt.Color
import java.nio.charset.StandardCharsets
import scala.jdk.CollectionConverters.*

object CommandsCommand extends SlashCommand:

  def name: String = "commands"

  private val Website = "https://exerinity.com/ex3/commands"

  private final case class Category(emoji: String, label: String, commands: Seq[SlashCommand])

  def data =
    Commands
      .slash(name, "🟩 TOOLS: commands thing")
      .addSubcommands(
        new SubcommandData("raw", "🟩 TOOLS: get the raw JSON of all commands"),
        new SubcommandData("list", "🟩 TOOLS: browse the commands")
      )

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    event.getSubcommandName match
      case "raw" =>
        val payload = DataArray.empty()
        publicCommands.foreach(cmd => payload.add(cmd.data.toData()))
        val bytes = new String(payload.toJson, StandardCharsets.UTF_8).getBytes(StandardCharsets.UTF_8)
        val file = FileUpload.fromData(bytes, "cmds.json")
        event.replyFiles(file).queue()
      case "list" =>
        event.replyEmbeds(homeEmbed).setComponents(homeRows(event.getUser.getId)*).queue()
      case _ => ()

  def onSelect(event: StringSelectInteractionEvent): Unit =
    val parts = event.getComponentId.split(":")
    if parts.length < 2 || !isOwnMenu(event, parts(1)) then return
    val userId = parts(1)
    val value = event.getValues.get(0)
    parts(0) match
      case "commands_category" =>
        categories.find(_.label == value) match
          case Some(category) =>
            event.editMessageEmbeds(categoryEmbed(category)).setComponents(categoryRows(category, userId)*).queue()
          case None => event.editMessageEmbeds(homeEmbed).setComponents(homeRows(userId)*).queue()
      case "commands_command" =>
        publicCommands.find(_.name == value) match
          case Some(cmd) =>
            event.editMessageEmbeds(commandEmbed(cmd)).setComponents(commandRows(cmd, userId)*).queue()
          case None => event.editMessageEmbeds(homeEmbed).setComponents(homeRows(userId)*).queue()
      case _ => ()

  def onButton(event: ButtonInteractionEvent): Unit =
    val parts = event.getComponentId.split(":")
    if parts.length < 2 || !isOwnMenu(event, parts(1)) then return
    val userId = parts(1)
    parts(0) match
      case "commands_back" =>
        categories.find(_.label == parts(2)) match
          case Some(category) =>
            event.editMessageEmbeds(categoryEmbed(category)).setComponents(categoryRows(category, userId)*).queue()
          case None => event.editMessageEmbeds(homeEmbed).setComponents(homeRows(userId)*).queue()
      case "commands_home" =>
        event.editMessageEmbeds(homeEmbed).setComponents(homeRows(userId)*).queue()
      case _ => ()

  private def isOwnMenu(event: GenericComponentInteractionCreateEvent, userId: String): Boolean =
    if event.getUser.getId == userId then true
    else
      event
        .replyEmbeds(EmbedBuilder().setColor(Color.RED).setDescription("This is not for you").build())
        .setEphemeral(true)
        .queue()
      false

  private def homeEmbed: MessageEmbed =
    val body = categories
      .map(c => s"${c.emoji} **${c.label}**: ${c.commands.size} commands")
      .mkString("\n")
    EmbedBuilder()
      .setColor(ExerinityCorpus.Accent)
      .setTitle("Commands")
      .setDescription(s"Choose a category to see its commands\n\n$body\n\nAlternatively, you can see a more detailed list here: **$Website**")
      .setFooter("Total command files: " + publicCommands.size)
      .build()

  private def homeRows(userId: String): Seq[ActionRow] =
    val menu = StringSelectMenu
      .create(s"commands_category:$userId")
      .setPlaceholder("Select a category")
      .setMaxValues(1)
    categories.take(25).foreach { c =>
      menu.addOption(c.label, c.label, s"${c.commands.size} commands", Emoji.fromUnicode(c.emoji))
    }
    Seq(ActionRow.of(menu.build()))

  private def categoryEmbed(category: Category): MessageEmbed =
    val body = category.commands
      .map(cmd => s"**/${cmd.name}**: ${splitDescription(cmd.data.getDescription)._2}")
      .mkString("\n")
    EmbedBuilder()
      .setColor(ExerinityCorpus.Accent)
      .setTitle(s"${category.emoji} ${category.label}")
      .setDescription(body.take(4096))
      .setFooter(s"${category.commands.size} commands")
      .build()

  private def categoryRows(category: Category, userId: String): Seq[ActionRow] =
    val menu = StringSelectMenu
      .create(s"commands_command:$userId")
      .setPlaceholder("Select a command")
      .setMaxValues(1)
    category.commands.take(25).foreach { cmd =>
      menu.addOption(s"/${cmd.name}", cmd.name, splitDescription(cmd.data.getDescription)._2.take(100))
    }
    Seq(
      ActionRow.of(menu.build()),
      ActionRow.of(Button.secondary(s"commands_home:$userId", "Back"))
    )

  private def commandEmbed(cmd: SlashCommand): MessageEmbed =
    val data = cmd.data
    val (prefix, description) = splitDescription(data.getDescription)
    val subcommands = data.getSubcommands.asScala.toSeq
    val groups = data.getSubcommandGroups.asScala.toSeq
    val usages =
      if subcommands.isEmpty && groups.isEmpty then
        Seq(usage(s"/${cmd.name}", None, data.getOptions.asScala.toSeq))
      else
        subcommands.map { sub =>
          usage(s"/${cmd.name} ${sub.getName}", Some(sub.getDescription), sub.getOptions.asScala.toSeq)
        } ++ groups.flatMap { group =>
          group.getSubcommands.asScala.toSeq.map { sub =>
            usage(
              s"/${cmd.name} ${group.getName} ${sub.getName}",
              Some(sub.getDescription),
              sub.getOptions.asScala.toSeq
            )
          }
        }
    EmbedBuilder()
      .setColor(ExerinityCorpus.Accent)
      .setTitle(s"/${cmd.name}")
      .setDescription(s"$description\n\n${usages.mkString("\n\n")}".take(4096))
      .setFooter(prefix)
      .build()

  private def usage(path: String, description: Option[String], options: Seq[OptionData]): String =
    val args = options
      .map(o => if o.isRequired then s"<${o.getName}>" else s"[${o.getName}]")
      .mkString(" ")
    val header = s"`${(path + " " + args).trim}`" +
      description.map(d => s" - ${splitDescription(d)._2}").getOrElse("")
    val lines = options.map { o =>
      val required = if o.isRequired then "required" else "optional"
      s"- **${o.getName}** (${o.getType.toString.toLowerCase}, $required): ${o.getDescription}"
    }
    (header +: lines).mkString("\n")

  private def commandRows(cmd: SlashCommand, userId: String): Seq[ActionRow] =
    val label = splitDescription(cmd.data.getDescription)._1.split(" ").last
    Seq(ActionRow.of(Button.secondary(s"commands_back:$userId:$label", "Back")))

  private def publicCommands: Seq[SlashCommand] =
    CommandCorpus.slashCommands.filterNot { cmd =>
      splitDescription(cmd.data.getDescription)._1.endsWith(CommandCategory.Owner.toString.toUpperCase)
    }

  private def categories: Seq[Category] =
    publicCommands
      .groupBy(cmd => splitDescription(cmd.data.getDescription)._1)
      .toSeq
      .map { case (prefix, cmds) =>
        val parts = prefix.split(" ")
        Category(parts.head, parts.last, cmds.sortBy(_.name))
      }
      .sortBy { c =>
        val order = CommandCategory.values.indexWhere(_.toString.equalsIgnoreCase(c.label))
        if order < 0 then Int.MaxValue else order
      }

  private def splitDescription(description: String): (String, String) =
    description.indexOf(": ") match
      case -1 => ("❔ OTHER", description)
      case i  => (description.take(i), description.drop(i + 2))
