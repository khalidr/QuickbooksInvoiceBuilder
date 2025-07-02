package com.jcube.quickbooks.model.online

import com.jcube.quickbooks.model.safeEnumCirceDecoder
import enumeratum.{CirceEnum, Enum, EnumEntry}
import io.circe.{Decoder, Encoder}
import io.circe.generic.semiauto.{deriveDecoder, deriveEncoder}

case class LinkedTxn(TxnId: String, TxnType: TxnType, TxnLineId: Option[String] = None)

object LinkedTxn {
  implicit val decoder: Decoder[LinkedTxn] = deriveDecoder
  implicit val encoder: Encoder[LinkedTxn] = deriveEncoder[LinkedTxn].mapJson(_.dropNullValues)
}

sealed abstract class TxnType extends EnumEntry

object TxnType extends Enum[TxnType] with CirceEnum[TxnType] {

  case object Invoice extends TxnType

  case object Payment extends TxnType

  case object Deposit extends TxnType

  case class Other(value: String) extends TxnType

  override implicit val circeDecoder: Decoder[TxnType] = safeEnumCirceDecoder(TxnType, Other.apply)

  override def values: IndexedSeq[TxnType] = findValues
}
