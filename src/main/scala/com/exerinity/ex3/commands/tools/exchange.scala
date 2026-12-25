package com.exerinity.ex3.commands.tools

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.corpus.GuardCorpus.with_key
import com.exerinity.ex3.corpus.OptionCorpus.flag
import com.exerinity.ex3.corpus.ReplyCorpus.{defer, deny, fail}
import com.exerinity.ex3.services.HttpJson
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.{
  CommandAutoCompleteInteractionEvent,
  SlashCommandInteractionEvent
}
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}
import net.dv8tion.jda.api.interactions.commands.Command
import net.dv8tion.jda.api.utils.data.{DataArray, DataObject}

import java.time.Instant
import scala.io.Source
import scala.util.Using

final case class CurrencyEntry(name: String, value: String, symbol: String)

object ExchangeCommand extends SlashCommand:

  def name: String = "exchange"

  private val Failure = "Error converting :x:"

  private val currencies: Seq[CurrencyEntry] = loadCurrencies()

  private def loadCurrencies(): Seq[CurrencyEntry] =
    val stream = getClass.getResourceAsStream("/exchange_currencies.json")
    if stream == null then Seq.empty
    else
      Using(Source.fromInputStream(stream, "UTF-8")) { src =>
        val arr = DataArray.fromJson(src.mkString)
        (0 until arr.length()).map { i =>
          val o = arr.getObject(i)
          CurrencyEntry(o.getString("name"), o.getString("value"), o.getString("symbol"))
        }
      }.get

  private val byCode: Map[String, CurrencyEntry] =
    currencies.map(c => c.value.toUpperCase -> c).toMap

  def data =
    Commands
      .slash(name, "🟩 TOOLS: calculate exchange rates between currencies")
      .addOptions(
        OptionData(OptionType.INTEGER, "amount", "Amount to convert", true),
        OptionData(OptionType.STRING, "from", "Base currency (type to search)", true)
          .setAutoComplete(true),
        OptionData(OptionType.STRING, "to", "Target currency (type to search)", true)
          .setAutoComplete(true),
        OptionData(OptionType.BOOLEAN, "concise", "only return the converted value", false)
      )

  override def autocomplete(event: CommandAutoCompleteInteractionEvent, ctx: Corpus): Unit =
    val focused = event.getFocusedOption
    val query = Option(focused.getValue).map(_.toLowerCase).getOrElse("")
    val choices = currencies
      .filter(c => c.name.toLowerCase.contains(query) || c.value.toLowerCase.contains(query))
      .take(25)
      .map(c => Command.Choice(s"${c.name} (${c.value})", c.value))
    event.replyChoices(choices*).queue()

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    val amount = event.getOption("amount").getAsInt
    val base = event.getOption("from").getAsString.toUpperCase
    val target = event.getOption("to").getAsString.toUpperCase

    if base == target then
      deny(event, "Currencies must differ :x:", ephemeral = true)
      return

    with_key(event, ctx.config.exchangeKey, "Exchange API key", ephemeral = true) { key =>
      defer(event, ctx, Failure) {
        val url =
          s"https://api.exchangeratesapi.io/v1/latest?access_key=$key&symbols=$base,$target"
        val response = HttpJson.get(url)
        if response.statusCode() >= 300 then fail(event, Failure)
        else
          val data = DataObject.fromJson(response.body())
          val rates = data.getObject("rates")
          if !data.getBoolean("success", false) || rates.isNull(base) || rates.isNull(target) then fail(event, Failure)
          else
            val rateFrom = rates.getDouble(base)
            val rateTo = rates.getDouble(target)
            val converted = amount * (rateTo / rateFrom)
            val fromCur = byCode.getOrElse(base, CurrencyEntry(base, base, base))
            val toCur = byCode.getOrElse(target, CurrencyEntry(target, target, target))
            if flag(event, "concise") then
              event.getHook
                .editOriginal(s"${toCur.symbol}${formatNum(converted)}")
                .queue()
            else
              val ts = data.getLong("timestamp", 0L)
              val embed = EmbedBuilder()
                .setColor(ExerinityCorpus.Accent)
                .setTitle(s"${toCur.symbol}${formatNum(converted)}")
                .setDescription(
                  s"${fromCur.symbol}${formatNum(amount.toDouble)} ${fromCur.name} ($base) -> ${toCur.symbol}${formatNum(converted)} ${toCur.name} ($target)"
                )
              if ts > 0 then embed.setTimestamp(Instant.ofEpochSecond(ts))
              event.getHook.editOriginalEmbeds(embed.build()).queue()
      }
    }

  private def formatNum(n: Double): String =
    f"$n%.2f"
