package com.exerinity.ex3.commands.media

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.corpus.ReplyCorpus.defer
import com.exerinity.ex3.services.HttpJson
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.build.{Commands, SubcommandData}
import net.dv8tion.jda.api.utils.data.DataObject

object AnimalCommand extends SlashCommand:

  def name: String = "animal"

  def data =
    Commands
      .slash(name, "🟪 MEDIA: get an animal photo")
      .addSubcommands(
        new SubcommandData("cat", "🟪 MEDIA: get a cat photo"),
        new SubcommandData("dog", "🟪 MEDIA: get a dog photo"),
        new SubcommandData("fox", "🟪 MEDIA: get a fox photo"),
        new SubcommandData("panda", "🟪 MEDIA: get a panda photo"),
        new SubcommandData("whale", "🟪 MEDIA: get a whale photo")
      )

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    defer(event, ctx, "Failed to get a photo :no_entry:") {
      val sub = event.getSubcommandName
      sub match
        case "cat" | "dog" | "fox" | "panda" | "whale" =>
          val url = sub match
            case "cat"   => "https://some-random-api.com/animal/cat"
            case "dog"   => "https://some-random-api.com/animal/dog"
            case "fox"   => "https://some-random-api.com/animal/fox"
            case "panda" => "https://some-random-api.com/animal/panda"
            case _       => "https://some-random-api.com/img/whale"
          val data = DataObject.fromJson(HttpJson.get(url).body())
          val image =
            if data.hasKey("image") then data.getString("image")
            else data.getString("link", "")
          val embed =
            EmbedBuilder().setDescription("Here you go:").setColor(ExerinityCorpus.Accent).setImage(image).build()
          event.getHook.editOriginalEmbeds(embed).queue()
        case _ =>
          event.getHook.editOriginal("How did you even get this?").queue()
    }
