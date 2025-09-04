package com.jcube.quickbooks.model.online

import cats.MonadThrow
import cats.implicits.toFunctorOps
import cats.syntax.option._
import com.jcube.quickbooks.model.GeneralError
import com.jcube.quickbooks.model.online.Invoice.InvoiceId
import com.jcube.quickbooks.model.online.Payment.{NameValuePair, PaymentId, PaymentLine}
import io.circe.generic.semiauto.{deriveDecoder, deriveEncoder}
import io.circe.{Decoder, Encoder, HCursor, Json, JsonObject}
import io.estatico.newtype.macros.newtype
import com.jcube.quickbooks.model.online.{LinkedTxn => PaymentLinkedTxn}
import java.time.{LocalDate, ZonedDateTime}

case class Payment(
                    ProjectRef: Option[NameValuePair],
                    CustomerRef: Option[CustomerRef],
                    DepositToAccountRef: Option[NameValuePair],
                    PaymentMethodRef: Option[NameValuePair],
                    PaymentRefNum: Option[String],
                    PrivateNote: Option[String],
                    TotalAmt: Option[Double],
                    UnappliedAmt: Option[Double],
                    ProcessPayment: Option[Boolean],
                    domain: Option[String],
                    sparse: Option[Boolean],
                    Id: PaymentId,
                    SyncToken: Option[String],
                    MetaData: Option[MetaData],
                    TxnDate: Option[LocalDate],
                    CurrencyRef: Option[CurrencyRef],
                    Line: List[PaymentLine],
                    LinkedTxn: Option[List[LinkedTxn]],
                    TxnSource: Option[String],
                    CreditCardPayment: Option[Json],
                    TaxExemptionRef: Option[NameValuePair]
                  ) {
  def withLinkedInvoice[F[_] : MonadThrow](invoiceId: InvoiceId): F[Payment] =
    for {
      unappliedAmt <- UnappliedAmt.liftTo[F](GeneralError(s"UnappliedAmount is empty for Payment $Id"))
    } yield this.copy(Line = this.Line :+ PaymentLine(unappliedAmt, List(PaymentLinkedTxn(invoiceId.value, TxnType.Invoice))))

  val isLinkedToInvoice: Boolean = Line.exists(_.LinkedTxn.nonEmpty)
}

case class PaymentResponse(Payment: Payment, time: ZonedDateTime)

object Payment {
  @newtype case class PaymentId(value: String)

  case class NameValuePair(value: Option[String],
                           name: Option[String] = None)

  object NameValuePair {
    implicit val encoder: Encoder[NameValuePair] = deriveEncoder[NameValuePair].mapJson(_.dropNullValues)
    implicit val decoder: Decoder[NameValuePair] = deriveDecoder
  }

  object PaymentId {
    implicit val decoder: Decoder[PaymentId] = (c: HCursor) => c.as[String].map(PaymentId.apply)
    implicit val encoder: Encoder[PaymentId] = (a: PaymentId) => Json.fromString(a.value)
  }

  case class PaymentLine(Amount: Double, LinkedTxn: List[LinkedTxn])

  object PaymentLine {
    implicit val decoder: Decoder[PaymentLine] = deriveDecoder
    implicit val encoder: Encoder[PaymentLine] = deriveEncoder
  }

  // used to update payments
  case class SlimPayment(id: PaymentId, paymentLine: PaymentLine)

  case class PaymentQueryKey(onOrAfterDate: LocalDate, customerRef: CustomerRef)

  case class QueryResponse(Payment: List[Payment], startPosition: Int, maxResults: Int)

  object QueryResponse {
    implicit val decoder: Decoder[QueryResponse] = deriveDecoder
    implicit val encoder: Encoder[QueryResponse] = deriveEncoder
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
  }

  implicit val paymentDecoder: Decoder[Payment] = deriveDecoder
  implicit val paymentEncoder: Encoder[Payment] = deriveEncoder[Payment].mapJson(_.dropNullValues)
}

case class DeletePaymentRequest(Id: PaymentId, SyncToken: String)

object DeletePaymentRequest {
  implicit val encoder: Encoder[DeletePaymentRequest] = deriveEncoder[DeletePaymentRequest].mapJson(_.dropNullValues)
  implicit val decoder: Decoder[DeletePaymentRequest] = deriveDecoder
}

case class DeletedPaymentResponseDetails(status: DeleteStatus, Id: PaymentId)

object DeletedPaymentResponseDetails {
  implicit val encoder: Encoder[DeletedPaymentResponseDetails] = deriveEncoder[DeletedPaymentResponseDetails].mapJson(_.dropNullValues)
  implicit val decoder: Decoder[DeletedPaymentResponseDetails] = deriveDecoder
}

case class DeletePaymentResponse(Payment: DeletedPaymentResponseDetails, time: ZonedDateTime)

object DeletePaymentResponse {
  implicit val encoder: Encoder[DeletePaymentResponse] = deriveEncoder[DeletePaymentResponse].mapJson(_.dropNullValues)
  implicit val decoder: Decoder[DeletePaymentResponse] = deriveDecoder
}
