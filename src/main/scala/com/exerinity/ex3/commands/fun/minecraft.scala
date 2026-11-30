package com.exerinity.ex3.commands.`fun`

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.services.HttpJson
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}
import net.dv8tion.jda.api.utils.FileUpload
import net.dv8tion.jda.api.utils.data.DataObject

import java.awt.Color

object MinecraftCommand extends SlashCommand:

  def name: String = "minecraft"

  def data =
    Commands
      .slash(name, "🟨 FUN: look up a Minecraft user")
      .addOptions(OptionData(OptionType.STRING, "username", "the Minecraft username to look up", true))

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    val username = event.getOption("username").getAsString
    try
      val profileResp =
        HttpJson.get(s"https://api.mojang.com/users/profiles/minecraft/$username")
      if profileResp.statusCode() != 200 then
        event.replyEmbeds(red("No results :no_entry:")).queue()
      else
        event.deferReply().queue(
          _ =>
            val data = DataObject.fromJson(profileResp.body())
            val uuid = data.getString("id")
            val name = data.getString("name")
            val av1 = HttpJson.getBytes(s"https://crafatar.com/avatars/$uuid").body()
            val av2 = HttpJson.getBytes(s"https://crafatar.com/renders/body/$uuid").body()
            val av3 = HttpJson.getBytes(s"https://crafatar.com/skins/$uuid").body()
            val embed1 = EmbedBuilder()
              .setTitle(name)
              .setColor(ExerinityCorpus.Accent)
              .setUrl(s"https://namemc.com/profile/$uuid")
              .setThumbnail("attachment://avatar.png")
              .addField("UUID", uuid, false)
              .build()
            val embed2 = EmbedBuilder()
              .setTitle("Skin and Body Render")
              .setColor(ExerinityCorpus.Accent)
              .setThumbnail("attachment://body.png")
              .setImage("attachment://skin.png")
              .setFooter("Renders courtesy of Crafatar (.com)")
              .build()
            event.getHook
              .editOriginalEmbeds(embed1, embed2)
              .setFiles(
                FileUpload.fromData(av1, "avatar.png"),
                FileUpload.fromData(av2, "body.png"),
                FileUpload.fromData(av3, "skin.png")
              )
              .queue()
          ,
          _.printStackTrace()
        )
    catch
      case _: Throwable => ()

  private def red(text: String) = EmbedBuilder().setColor(Color.RED).setDescription(text).build()
