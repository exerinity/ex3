package com.exerinity.ex3.services

import net.dv8tion.jda.api.utils.data.{DataArray, DataObject, DataType}

object Json:

  def opt_string(o: DataObject, key: String): Option[String] =
    if o.isNull(key) then None
    else Option(o.getString(key, null)).filter(_.nonEmpty)

  def opt_object(o: DataObject, key: String): Option[DataObject] =
    if o.isType(key, DataType.OBJECT) then Some(o.getObject(key)) else None

  def opt_array(o: DataObject, key: String): Option[DataArray] =
    if o.isType(key, DataType.ARRAY) then Some(o.getArray(key)) else None

  def objects(array: DataArray): Seq[DataObject] =
    (0 until array.length()).filter(array.isType(_, DataType.OBJECT)).map(array.getObject)

  def objects(o: DataObject, key: String): Seq[DataObject] =
    opt_array(o, key).map(objects(_)).getOrElse(Seq.empty)

  def strings(array: DataArray): Seq[String] =
    (0 until array.length()).filterNot(array.isNull).map(array.getString)

  def strings(o: DataObject, key: String): Seq[String] =
    opt_array(o, key).map(strings(_)).getOrElse(Seq.empty)
