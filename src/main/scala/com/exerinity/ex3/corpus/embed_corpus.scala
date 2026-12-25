package com.exerinity.ex3.corpus

import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.entities.MessageEmbed

import java.awt.Color

object EmbedCorpus:

  def red(text: String): MessageEmbed =
    EmbedBuilder().setColor(Color.RED).setDescription(text).build()

  def accentDescription(text: String): MessageEmbed =
    EmbedBuilder().setColor(ExerinityCorpus.Accent).setDescription(text).build()
