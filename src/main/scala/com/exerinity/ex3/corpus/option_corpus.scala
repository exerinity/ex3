package com.exerinity.ex3.corpus

import net.dv8tion.jda.api.interactions.commands.CommandInteractionPayload

object OptionCorpus:

  def opt_text(event: CommandInteractionPayload, name: String): Option[String] =
    Option(event.getOption(name)).map(_.getAsString).filter(_.nonEmpty)

  def number(event: CommandInteractionPayload, name: String, default: Int): Int =
    Option(event.getOption(name)).map(_.getAsInt).getOrElse(default)

  def flag(event: CommandInteractionPayload, name: String, default: Boolean = false): Boolean =
    Option(event.getOption(name)).map(_.getAsBoolean).getOrElse(default)
