package com.exerinity.ex3

import com.exerinity.ex3.config.BotConfig
import com.exerinity.ex3.corpus.CommandCorpus
import com.exerinity.ex3.corpus.DeploymentCorpus

import net.dv8tion.jda.api.utils.data.DataArray

object Deploy:

  def main(args: Array[String]): Unit =
    val payload = CommandCorpus.toDeployPayload
    if payload.length() == 0 && !allowEmptyDeploy then
      System.err.println("No corpus commands")
      sys.exit(1)

    val config = BotConfig.load()
    val body =
      if allowEmptyDeploy && payload.length() == 0 then DataArray.empty()
      else payload

    val count = DeploymentCorpus.upsertGlobal(config, body)
    println(
      if count == 0 then "Cleared"
      else s"Successfully registered $count"
    )

  private def allowEmptyDeploy: Boolean =
    sys.env.get("DEPLOY_ALLOW_EMPTY").contains("1")
