package com.jcube.quickbooks.model.online

import com.jcube.quickbooks.model.online.Invoice.InvoiceId
import com.jcube.quickbooks.model.online.Payment.PaymentId
import enumeratum.{CirceEnum, Enum, EnumEntry}
import io.circe.{Decoder, Encoder, HCursor, Json}
import io.estatico.newtype.macros.newtype

import java.time.ZonedDateTime

case class Payment(
                    CustomerRef: Option[CustomerRef],
                    DepositToAccountRef: Option[AccountRef],
                    PaymentRefNum: Option[String],
                    TotalAmt: Option[Double],
                    UnappliedAmt: Option[Double],
                    ProcessPayment: Option[Boolean],
                    domain: Option[String],
                    sparse: Option[Boolean],
                    Id: PaymentId,
                    SyncToken: Option[String],
                    MetaData: Option[MetaData],
                    TxnDate: Option[String],
                    CurrencyRef: Option[CurrencyRef],
                    Line: List[PaymentLine]
                  )

case class PaymentResponse(Payment: Payment, time: ZonedDateTime)

object Payment {
  @newtype case class PaymentId(value: String)
  object PaymentId {
    implicit val decoder: Decoder[PaymentId] = (c: HCursor) => c.as[String].map(PaymentId.apply)
    implicit val encoder: Encoder[PaymentId] = (a: PaymentId) => Json.fromString(a.value)
  }

  //implicit val decoder: Decoder[Payment] = deriveDecoder[Payment]
}

case class AccountRef(value: Option[String])

//case class MetaData(CreateTime: Option[String], LastUpdatedTime: Option[String])

//case class CurrencyRef(value: Option[String], name: Option[String])

case class PaymentLine(Amount: Double, LinkedTxn: List[LinkedTxn])

case class LinkedTxn(TxnId: InvoiceId, TxnType: String)

object LinkedTxn {
  sealed trait TxnType extends EnumEntry

  object TxnType extends Enum[TxnType] with CirceEnum[TxnType] {
    case object Payment extends TxnType

    override def values: IndexedSeq[TxnType] = findValues
  }
}

// used to update payments
case class SlimPayment(id: PaymentId, paymentLine: PaymentLine)
