package com.exerinity.ex3.corpus

import com.exerinity.ex3.config.BotConfig
import com.exerinity.ex3.services.HttpJson
import net.dv8tion.jda.api.utils.data.DataArray

object DeploymentCorpus:

  private val ApiBase = "https://discord.com/api/v10"

  def upsertGlobal(config: BotConfig, commands: DataArray): Int =
    val url = s"$ApiBase/applications/${config.applicationId}/commands"
    val json = new String(commands.toJson, java.nio.charset.StandardCharsets.UTF_8)
    val response = HttpJson.putJson(url, s"Bot ${config.token}", json)
    if response.statusCode() >= 300 then
      throw new RuntimeException(
        s"Discord command deploy failed (${response.statusCode()}): ${response.body()}"
      )
    DataArray.fromJson(response.body()).length()
