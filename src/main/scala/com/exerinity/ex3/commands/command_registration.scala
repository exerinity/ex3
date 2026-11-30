package com.exerinity.ex3.commands

import net.dv8tion.jda.api.interactions.commands.build.CommandData
import net.dv8tion.jda.api.utils.data.{DataArray, DataObject}

object CommandRegistration:

  def augment(command: CommandData): DataObject =
    augment(command.toData())

  def augment(data: DataObject): DataObject =
    val integrationTypes = DataArray.empty().add(Integer.valueOf(0)).add(Integer.valueOf(1))
    val contexts = DataArray.empty().add(0).add(1).add(2)
    data.put("integration_types", integrationTypes).put("contexts", contexts)
