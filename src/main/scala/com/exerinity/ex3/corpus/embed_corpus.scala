package com.exerinity.ex3.corpus

import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.entities.MessageEmbed

object EmbedCorpus:

  def accentDescription(text: String): MessageEmbed =
    EmbedBuilder().setColor(ExerinityCorpus.Accent).setDescription(text).build()
