package com.exerinity.ex3.commands.tools

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.{
  CommandAutoCompleteInteractionEvent,
  SlashCommandInteractionEvent
}
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}
import net.dv8tion.jda.api.interactions.commands.Command

import java.awt.Color

object TranslateCommand extends SlashCommand:

  def name: String = "translate"

  def data =
    Commands
      .slash(name, "🟩 TOOLS: translate text")
      .addOptions(
        OptionData(OptionType.STRING, "text", "text to translate", true),
        OptionData(OptionType.STRING, "from", "the language your text is in (type to search)", true)
          .setAutoComplete(true),
        OptionData(OptionType.STRING, "to", "language to translate to (type to search)", true)
          .setAutoComplete(true),
        OptionData(OptionType.BOOLEAN, "ephemeral", "reply privately"),
        OptionData(OptionType.BOOLEAN, "only_result", "only return the translated text")
      )

  override def autocomplete(event: CommandAutoCompleteInteractionEvent, ctx: Corpus): Unit =
    val query = Option(event.getFocusedOption.getValue).getOrElse("")
    val choices = TranslateLogic.autocompleteChoices(query).map { case (label, value) =>
      new Command.Choice(label, value)
    }
    event.replyChoices(choices*).queue()

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    val text = Option(event.getOption("text")).map(_.getAsString).getOrElse("").trim
    val lang1 = event.getOption("from").getAsString
    val lang2 = event.getOption("to").getAsString
    val ephemeral = Option(event.getOption("ephemeral")).exists(_.getAsBoolean)
    val onlyResult = Option(event.getOption("only_result")).exists(_.getAsBoolean)
    if text.isEmpty then
      event
        .replyEmbeds(red("Give me some text to translate :no_entry:"))
        .setEphemeral(true)
        .queue()
    else if lang2 == "auto" then
      event
        .replyEmbeds(red("The target language can't be auto :no_entry:"))
        .setEphemeral(true)
        .queue()
    else if lang1 == lang2 then
      event
        .replyEmbeds(red("The source and target languages cannot be the same :no_entry:"))
        .setEphemeral(true)
        .queue()
    else
      (ctx.config.cloudflareApiKey, ctx.config.cloudflareAccountId) match
        case (None, _) | (_, None) =>
          event
            .replyEmbeds(red("Cloudflare credentials are not configured :x:"))
            .setEphemeral(ephemeral)
            .queue()
        case (Some(apiKey), Some(accountId)) =>
          event.deferReply(ephemeral).queue(
            _ =>
              TranslateLogic.translate(apiKey, accountId, text, lang1, lang2, contextMenu = false) match
                case TranslateLogic.TranslateOutcome.Ok(r) =>
                  if onlyResult then event.getHook.editOriginal(r.translation).queue()
                  else
                    val fromName = TranslateLogic.autoLangMap.getOrElse(r.language, r.language)
                    val toName = TranslateLogic.autoLangMap.getOrElse(lang2, lang2)
                    val embed = EmbedBuilder()
                      .setColor(ExerinityCorpus.Accent)
                      .setTitle(s"$fromName → $toName")
                      .setDescription(r.translation)
                      .build()
                    event.getHook.editOriginalEmbeds(embed).queue()
                case TranslateLogic.TranslateOutcome.ShowRaw(raw) =>
                  event.getHook.editOriginal(raw).queue()
                case TranslateLogic.TranslateOutcome.Fail(content) =>
                  if content.contains('\n') || content.length > 150 then
                    event.getHook.editOriginal(content).queue()
                  else event.getHook.editOriginalEmbeds(red(content)).queue()
            ,
            _.printStackTrace()
          )

  private def red(text: String) = EmbedBuilder().setColor(Color.RED).setDescription(text).build()
