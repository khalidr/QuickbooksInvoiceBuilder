package com.jcube.quickbooks.model.online

import com.jcube.quickbooks.model.safeEnumCirceDecoder
import enumeratum.{CirceEnum, Enum, EnumEntry}
import io.circe.Decoder

sealed abstract class DeleteStatus(override val entryName: String) extends EnumEntry

object DeleteStatus extends Enum[DeleteStatus] with CirceEnum[DeleteStatus] {
  case object Deleted extends DeleteStatus("Deleted")

  case class Other(value: String) extends DeleteStatus(value)

  override def values: IndexedSeq[DeleteStatus] = findValues

  override implicit val circeDecoder: Decoder[DeleteStatus] = safeEnumCirceDecoder(DeleteStatus, Other.apply)
}
