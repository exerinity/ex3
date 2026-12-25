package com.exerinity.ex3.services

import com.exerinity.ex3.commands.media.{
  NewsCommand,
  RobloxCommand,
  SteamCommand,
  ThumbnailCommand,
  UnsplashCommand,
  YoutubeCommand
}
import com.exerinity.ex3.commands.tools.{CommandsCommand, RemindCommand}
import com.exerinity.ex3.corpus.Corpus
import net.dv8tion.jda.api.events.interaction.component.{
  ButtonInteractionEvent,
  StringSelectInteractionEvent
}

object ComponentHandler:

  def handleButton(event: ButtonInteractionEvent, ctx: Corpus): Unit =
    event.getComponentId match
      case "remind_dm" | "remind_here" =>
        RemindCommand.onButton(event, ctx)
      case "previous" | "next" =>
        NewsCommand.onPageButton(event)
      case "unsplash_previous" | "unsplash_next" =>
        UnsplashCommand.onPageButton(event)
      case id if id.startsWith("commands_") =>
        CommandsCommand.onButton(event)
      case _ => ()

  def handleSelect(event: StringSelectInteractionEvent, ctx: Corpus): Unit =
    event.getComponentId match
      case "select_video"      => YoutubeCommand.onVideoSelect(event, ctx)
      case "select_thumbnail"  => ThumbnailCommand.onVideoSelect(event, ctx)
      case "steam_game_select"  => SteamCommand.onGameSelect(event, ctx)
      case "roblox_game_select" => RobloxCommand.onGameSelect(event, ctx)
      case id if id.startsWith("commands_") => CommandsCommand.onSelect(event)
      case _                      => ()