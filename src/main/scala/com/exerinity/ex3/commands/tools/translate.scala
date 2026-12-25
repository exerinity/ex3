package com.exerinity.ex3.commands.tools

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.corpus.GuardCorpus.with_cloudflare
import com.exerinity.ex3.corpus.OptionCorpus.{flag, opt_text}
import com.exerinity.ex3.corpus.ReplyCorpus.{defer, deny, fail}
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.{
  CommandAutoCompleteInteractionEvent,
  SlashCommandInteractionEvent
}
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}
import net.dv8tion.jda.api.interactions.commands.Command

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
    val text = opt_text(event, "text").getOrElse("").trim
    val lang1 = event.getOption("from").getAsString
    val lang2 = event.getOption("to").getAsString
    val ephemeral = flag(event, "ephemeral")
    if text.isEmpty then deny(event, "Give me some text to translate :no_entry:", ephemeral = true)
    else if lang2 == "auto" then deny(event, "The target language can't be auto :no_entry:", ephemeral = true)
    else if lang1 == lang2 then
      deny(event, "The source and target languages cannot be the same :no_entry:", ephemeral = true)
    else
      with_cloudflare(event, ctx, ephemeral) { (apiKey, accountId) =>
        defer(event, ctx, ephemeral = ephemeral) {
          TranslateLogic.translate(apiKey, accountId, text, lang1, lang2, contextMenu = false) match
            case TranslateLogic.TranslateOutcome.Ok(r) =>
              if flag(event, "only_result") then event.getHook.editOriginal(r.translation).queue()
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
              else fail(event, content)
        }
      }
