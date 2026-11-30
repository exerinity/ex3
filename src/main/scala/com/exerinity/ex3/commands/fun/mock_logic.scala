package com.exerinity.ex3.commands.`fun`

object MockLogic:

  def mockText(input: String): String =
    var toggle = true
    input.map { char =>
      if char.isLetter then
        toggle = !toggle
        if toggle then char.toUpper else char.toLower
      else char
    }.mkString
