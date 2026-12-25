package com.exerinity.ex3.corpus

object LinkCorpus:

  val Website: String = "https://exerinity.com/ex3"
  val CommandsList: String = s"$Website/commands"
  val UserAgent: String = "ex3-discord-bot - https://exerinity.com/"

  def invite(client_id: String): String =
    s"https://discord.com/oauth2/authorize?client_id=$client_id"
