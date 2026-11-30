package com.exerinity.ex3.commands.`fun`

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
import net.dv8tion.jda.api.utils.data.DataObject

import java.awt.Color
import scala.io.Source
import scala.util.Using

object BeamngCommand extends SlashCommand:

  def name: String = "beamng"

  private val cap = Map(
    "grand marshal" -> "Grand Marshal",
    "fcv"           -> "FCV",
    "etk"           -> "ETK",
    "800-series"    -> "800-Series",
    "k-series"      -> "K-Series",
    "i-series"      -> "I-Series",
    "legran"        -> "LeGran",
    "d-series"      -> "D-Series",
    "h-series"      -> "H-Series",
    "t-series"      -> "T-Series",
    "bx-series"     -> "BX-Series",
    "dt40l"         -> "DT40L",
    "sp"            -> "SP",
    "sbr4"          -> "SBR4/eSBR",
    "md-series"     -> "MD-Series",
    "fpu"           -> "FPU"
  )

  private val dataByMake: Map[String, Seq[DataObject]] = loadData()

  private def loadData(): Map[String, Seq[DataObject]] =
    val stream = getClass.getResourceAsStream("/bng_cars.json")
    if stream == null then Map.empty
    else
      Using(Source.fromInputStream(stream, "UTF-8")) { src =>
        val root = DataObject.fromJson(src.mkString)
        import scala.jdk.CollectionConverters._
        root
          .keys()
          .asScala
          .map { make =>
            val arr = root.getArray(make)
            val vehicles = (0 until arr.length()).map(arr.getObject)
            make.toLowerCase -> vehicles.toSeq
          }
          .toMap
      }.getOrElse(Map.empty)

  private def capFirst(str: String): String =
    val low = str.toLowerCase
    cap.getOrElse(low, if str.isEmpty then str else s"${str.head.toUpper}${str.tail.toLowerCase}")

  def data =
    Commands
      .slash(name, "🟨 FUN: get info on a BeamNG car")
      .addOptions(
        OptionData(OptionType.STRING, "make", "the make, e.g., Bruckell", true).setAutoComplete(true),
        OptionData(OptionType.STRING, "model", "the model, e.g., Bastion", true).setAutoComplete(true)
      )

  override def autocomplete(event: CommandAutoCompleteInteractionEvent, ctx: Corpus): Unit =
    val focused = event.getFocusedOption
    val input = Option(focused.getValue).getOrElse("").toLowerCase
    focused.getName match
      case "make" =>
        val choices = dataByMake.keys
          .filter(_.contains(input))
          .take(25)
          .map(m => new Command.Choice(capFirst(m), m))
          .toSeq
        event.replyChoices(choices*).queue()
      case "model" =>
        val make = Option(event.getOption("make")).map(_.getAsString.toLowerCase)
        val choices = make
          .flatMap(dataByMake.get)
          .getOrElse(Seq.empty)
          .filter(v => v.getString("model", "").toLowerCase.contains(input))
          .take(25)
          .map(v => new Command.Choice(capFirst(v.getString("model", "")), v.getString("model", "").toLowerCase))
        event.replyChoices(choices*).queue()
      case _ => event.replyChoices().queue()

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    val make = event.getOption("make").getAsString.toLowerCase
    val model = event.getOption("model").getAsString.toLowerCase
    val make2 = capFirst(make)
    val model2 = capFirst(model)
    dataByMake.get(make) match
      case None =>
        event.replyEmbeds(red(s"$make2 is not a valid make :x:")).queue()
      case Some(vehicles) =>
        vehicles.find(v => v.getString("model", "").equalsIgnoreCase(model)) match
          case None =>
            event.replyEmbeds(red(s"$model2 does not exist for $make2 :x:")).queue()
          case Some(vehicle) =>
            val dt = fieldText(vehicle, "drivetrain")
            val transmission = fieldText(vehicle, "transmission")
            val style = fieldText(vehicle, "style")
            val embed = EmbedBuilder()
              .setColor(ExerinityCorpus.Accent)
              .setAuthor(make2)
              .setTitle(model2)
              .setDescription(vehicle.getString("description", ""))
            embed.addField("Country", vehicle.getString("country", "") + " ", true)
            embed.addField("Style", style + " ", true)
            embed.addField("Transmission", transmission + " ", true)
            embed.addField("Year", vehicle.getString("year", "") + " ", true)
            embed.addField("Drivetrain", dt + " ", true)
            embed.addField("Value", vehicle.getString("value", "") + " ", true)
            embed.addField("Weight", vehicle.getString("weight", "") + " ", true)
            embed.addField("0 to 100 km/h", vehicle.getString("0to100", "") + " ", true)
            embed.addField("Engines", vehicle.getString("engines", "") + " ", true)
            embed.addField("Intake", vehicle.getString("intake", ""), true)
            embed.addField("Fuel", vehicle.getString("fuel", ""), true)
            val slogan = vehicle.getString("slogan", "")
            if slogan.nonEmpty then embed.addField("Slogan", slogan, false)
            event.replyEmbeds(embed.build()).queue()

  private def fieldText(vehicle: DataObject, key: String): String =
    if !vehicle.isNull(key) then
      val arr = vehicle.getArray(key)
      if arr != null then (0 until arr.length()).map(arr.getString).mkString(", ")
      else vehicle.getString(key, "")
    else ""

  private def red(text: String) = EmbedBuilder().setColor(Color.RED).setDescription(text).build()
