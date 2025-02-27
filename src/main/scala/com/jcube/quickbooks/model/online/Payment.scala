package com.jcube.quickbooks.model.online

import cats.MonadThrow
import cats.implicits.toFunctorOps
import cats.syntax.option._
import com.jcube.quickbooks.model.{GeneralError, safeEnumCirceDecoder}
import com.jcube.quickbooks.model.online.Invoice.InvoiceId
import com.jcube.quickbooks.model.online.Payment.PaymentId
import com.jcube.quickbooks.model.online.PaymentQueryKey.UnappliedAmount
import com.jcube.quickbooks.model.online.PaymentQueryResponse.QueryResponse
import enumeratum.{CirceEnum, Enum, EnumEntry}
import io.circe.generic.semiauto.{deriveDecoder, deriveEncoder}
import io.circe.{Decoder, Encoder, HCursor, Json, JsonObject}
import io.estatico.newtype.macros.newtype

import java.time.{LocalDate, ZonedDateTime}

case class Payment(
                    //CustomerRef: Option[CustomerRef],
                    //DepositToAccountRef: Option[AccountRef],
                    //PaymentRefNum: Option[String],
                    TotalAmt: Option[Double],
                    UnappliedAmt: Option[Double],
                    ProcessPayment: Option[Boolean],
                    domain: Option[String],
                    sparse: Option[Boolean],
                    Id: PaymentId,
                    //SyncToken: Option[String],
                    //MetaData: Option[MetaData],
                    TxnDate: Option[String],
                    //CurrencyRef: Option[CurrencyRef],
                    Line: List[PaymentLine]
                  ) {
  def withLinkedInvoice[F[_] : MonadThrow](invoiceId: InvoiceId): F[Payment] =
    for {
      unappliedAmt <- UnappliedAmt.liftTo[F](GeneralError(s"UnappliedAmount is empty for Payment $Id"))
    } yield this.copy(Line = this.Line :+ PaymentLine(unappliedAmt, List(LinkedTxn(invoiceId, TxnType.Invoice))))

  val isLinkedToInvoice: Boolean = Line.exists(_.LinkedTxn.nonEmpty)
}

case class PaymentResponse(Payment: Payment, time: ZonedDateTime)

object Payment {
  @newtype case class PaymentId(value: String)

  object PaymentId {
    implicit val decoder: Decoder[PaymentId] = (c: HCursor) => c.as[String].map(PaymentId.apply)
    implicit val encoder: Encoder[PaymentId] = (a: PaymentId) => Json.fromString(a.value)
  }

  implicit val paymentDecoder: Decoder[Payment] = deriveDecoder
  implicit val paymentEncoder: Encoder[Payment] = deriveEncoder

}

case class AccountRef(value: Option[String])

object AccountRef {
  implicit val encoder: Encoder[AccountRef] = deriveEncoder
  implicit val decoder: Decoder[AccountRef] = deriveDecoder
}

//case class MetaData(CreateTime: Option[String], LastUpdatedTime: Option[String])

//case class CurrencyRef(value: Option[String], name: Option[String])

case class PaymentLine(Amount: Double, LinkedTxn: List[LinkedTxn])

object PaymentLine {
  implicit val decoder: Decoder[PaymentLine] = deriveDecoder
  implicit val encoder: Encoder[PaymentLine] = deriveEncoder
}

case class LinkedTxn(TxnId: InvoiceId, TxnType: TxnType)

object LinkedTxn {
  implicit val decoder: Decoder[LinkedTxn] = deriveDecoder
  implicit val encoder: Encoder[LinkedTxn] = deriveEncoder
}

sealed abstract class TxnType extends EnumEntry
object TxnType extends Enum[TxnType] with CirceEnum[TxnType] {

  case object Invoice extends TxnType
  case object Payment extends TxnType
  case class Other(value: String) extends TxnType

  override implicit val circeDecoder: Decoder[TxnType] = safeEnumCirceDecoder(TxnType, Other.apply)

  override def values: IndexedSeq[TxnType] = findValues
}

// used to update payments
case class SlimPayment(id: PaymentId, paymentLine: PaymentLine)

case class PaymentQueryKey(onOrAfterDate: LocalDate, customerRef: CustomerRef)

object PaymentQueryKey {
  @newtype case class UnappliedAmount(double: Double)
}

case class PaymentQueryResponse(QueryResponse: Option[QueryResponse], time: ZonedDateTime)

object PaymentQueryResponse {
  implicit val decoder: Decoder[PaymentQueryResponse] = {
    (c: HCursor) => {
      for {
        queryResponseJson <- c.downField("QueryResponse").as[JsonObject]
        queryResponse <- {
          //import io.circe.generic.codec.DerivedAsObjectCodec.deriveCodec
          if (queryResponseJson.isEmpty) Right(None) else queryResponseJson.toJson.as[QueryResponse].map(_.some)
        }
        time <- c.downField("time").as[String].map(ZonedDateTime.parse)
      } yield PaymentQueryResponse(queryResponse, time)
    }
  }

  case class QueryResponse(Payment: List[Payment], startPosition: Int, maxResults: Int)

  object QueryResponse {
    implicit val decoder: Decoder[QueryResponse] = deriveDecoder
    implicit val encoder: Encoder[QueryResponse] = deriveEncoder
  }

}
