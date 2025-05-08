package com.jcube.quickbooks.model.online

import com.jcube.quickbooks.model.online.Deposit.{DepositId, DepositToAccountRef}
import com.jcube.quickbooks.model.safeEnumCirceDecoder
import enumeratum.{CirceEnum, Enum, EnumEntry}
import io.circe.generic.semiauto.{deriveDecoder, deriveEncoder}
import io.circe.{Decoder, Encoder, HCursor, Json}
import io.estatico.newtype.macros.newtype

case class Deposit(
                    DepositToAccountRef: DepositToAccountRef,
                    TotalAmt: Double,
                    domain: String,
                    sparse: Boolean,
                    Id: DepositId,
                    SyncToken: String,
                    MetaData: Option[Deposit.MetaData],
                    TxnDate: Option[String],
                    CurrencyRef: Option[Deposit.CurrencyRef],
                    Line: List[Deposit.Line],
                    TxnTaxDetail: Option[Json]
                  ) {
  def withoutPayment(paymentId: Payment.PaymentId): Deposit = {
    val updatedLines = Line.map { line =>
      val updatedLinkedTxn = line.LinkedTxn.map(_.filterNot(_.TxnId == paymentId.value))
      line.copy(LinkedTxn = updatedLinkedTxn)
    }
    this.copy(Line = updatedLines)
  }

  def toSparseDepositUpdate: PartialDeposit = PartialDeposit(
    sparse = true,
    DepositToAccountRef = this.DepositToAccountRef,
    Id = Id,
    SyncToken = SyncToken,
    Line = Line
  )
}

case class PartialDeposit(
                           DepositToAccountRef: DepositToAccountRef,
                           //TotalAmt: Double,
                           //domain: String,
                           sparse: Boolean,
                           Id: DepositId,
                           SyncToken: String,
                           Line: List[Deposit.Line],
                           //TxnTaxDetail: Option[Map[String, String]]
                         )
object PartialDeposit {
  implicit val decoder: Decoder[PartialDeposit] = deriveDecoder
  implicit val encoder: Encoder[PartialDeposit] = deriveEncoder
}

object Deposit {

  @newtype case class DepositId(value: String)

  object DepositId {
    implicit val decoder: Decoder[DepositId] = (c: HCursor) => c.as[String].map(DepositId.apply)
    implicit val encoder: Encoder[DepositId] = (a: DepositId) => Json.fromString(a.value)
  }
  case class DepositToAccountRef(value: String, name: Option[String])

  object DepositToAccountRef {
    implicit val decoder: Decoder[DepositToAccountRef] = deriveDecoder
    implicit val encoder: Encoder[DepositToAccountRef] = deriveEncoder
  }

  case class MetaData(CreateTime: Option[String], LastUpdatedTime: Option[String])

  object MetaData {
    implicit val decoder: Decoder[MetaData] = deriveDecoder
    implicit val encoder: Encoder[MetaData] = deriveEncoder
  }

  sealed trait DetailType extends EnumEntry

  object DetailType extends Enum [DetailType ] with CirceEnum[DetailType]{
    case object DepositLineDetail extends DetailType

    override def values: IndexedSeq[DetailType] = findValues
  }

  case class DepositLineDetail(AccountRef:Option[AccountRef], PaymentMethodRef:Option[PaymentMethodRef])

  object DepositLineDetail {
    def apply(accountId: String): DepositLineDetail = DepositLineDetail(AccountRef = Some(AccountRef(accountId)), None)

    implicit val decoder: Decoder[DepositLineDetail] = deriveDecoder
    implicit val encoder: Encoder[DepositLineDetail] = deriveEncoder
  }

  case class AccountRef(value: String)

  object AccountRef {
    implicit val decoder: Decoder[AccountRef] = deriveDecoder
    implicit val encoder: Encoder[AccountRef] = deriveEncoder
  }

  case class PaymentMethodRef(value: String)

  object PaymentMethodRef {
    implicit val decoder: Decoder[PaymentMethodRef] = deriveDecoder
    implicit val encoder: Encoder[PaymentMethodRef] = deriveEncoder
  }

  case class Line(Amount: Double, LinkedTxn: Option[List[LinkedTxn]], DetailType: Option[Deposit.DetailType], DepositLineDetail: Option[DepositLineDetail])

  object Line {
    implicit val decoder: Decoder[Line] = deriveDecoder
    implicit val encoder: Encoder[Line] = deriveEncoder
  }

  case class CurrencyRef(value: String, name: String)

  object CurrencyRef {
    implicit val decoder: Decoder[CurrencyRef] = deriveDecoder
    implicit val encoder: Encoder[CurrencyRef] = deriveEncoder
  }

  case class LinkedTxn(TxnId: String, TxnType: TxnType, TxnLineId: Option[String] = None)

  sealed abstract class TxnType extends EnumEntry

  object TxnType extends Enum[TxnType] with CirceEnum[TxnType] {

    case object Payment extends TxnType

    case class Other(value: String) extends TxnType

    override implicit val circeDecoder: Decoder[TxnType] = safeEnumCirceDecoder(TxnType, Other.apply)

    override def values: IndexedSeq[TxnType] = findValues
  }

  object LinkedTxn {
    implicit val decoder: Decoder[LinkedTxn] = deriveDecoder
    implicit val encoder: Encoder[LinkedTxn] = deriveEncoder
  }

  implicit val decoder: Decoder[Deposit] = deriveDecoder
  implicit val encoder: Encoder[Deposit] = deriveEncoder
}

case class DepositResponse(Deposit: Deposit, time: String)

object DepositResponse {
  implicit val decoder: Decoder[DepositResponse] = deriveDecoder
  implicit val encoder: Encoder[DepositResponse] = deriveEncoder
}
