package com.jcube.quickbooks.model.online


import cats.implicits.{catsSyntaxEitherId, catsSyntaxOptionId}
import com.jcube.quickbooks.model.online.DetailType.Other
import com.jcube.quickbooks.model.online.Invoice.{DocNumber, InvoiceId}
import com.jcube.quickbooks.model.online.InvoiceQueryResponse.QueryResponse
import com.jcube.quickbooks.model.safeEnumCirceDecoder
import enumeratum._
import io.circe.generic.semiauto.{deriveDecoder, deriveEncoder}
import io.circe.syntax.EncoderOps
import io.circe.{Decoder, Encoder, HCursor, Json}
import io.estatico.newtype.macros.newtype

import java.time.{LocalDate, ZonedDateTime}

case class Invoice(
                    //                    allowIPNPayment: Boolean,
                    //                    allowOnlinePayment: Boolean,
                    //                    allowOnlineCreditCardPayment: Boolean,
                    //                    allowOnlineACHPayment: Boolean,
                    //                    domain: String,
                    //                    sparse: Boolean,
                    //                    id: String,
                                        SyncToken: Option[String],
                    //                    metaData: MetaData,
                    //                    customField: List[CustomField],
                    Id: Option[InvoiceId],
                    DocNumber: DocNumber,
                    //                    txnDate: String,
                    //                    currencyRef: CurrencyRef,
                    //LinkedTxn: List[LinkedTxn],
                    Line: List[Line],
                    TxnTaxDetail: TxnTaxDetail,
                    CustomerRef: CustomerRef,
                    //                    customerMemo: Option[CustomerMemo],
                    //                    freeFormAddress: Boolean,
                    //                    salesTermRef: SalesTermRef,
                    DueDate: Option[LocalDate],
                    //                    totalAmt: Double,
                    //                    applyTaxAfterDiscount: Boolean,
                    //                    printStatus: String,
                    //                    emailStatus: String,
                    BillEmail: Option[BillEmail],
                    TxnDate: Option[LocalDate]
                    //                    balance: Double,
                    //                    taxExemptionRef: Option[TaxExemptionRef]
                  )


case class CustomField(
                        definitionId: String,
                        name: String,
                        `type`: String
                      )

case class CurrencyRef(
                        value: String,
                        name: String
                      )


sealed trait Line {
  def DetailType: DetailType
}

case class DefaultLine(DetailType: DetailType) extends Line


object Line {
  implicit val decoder: Decoder[Line] = Decoder.instance { cursor =>
    cursor.downField("DetailType").as[DetailType].flatMap {
      case DetailType.SalesItemLineDetail => cursor.as[SalesItemLine]
      case DetailType.DiscountLineDetail => cursor.as[DiscountLine]
      case other: Other => DefaultLine(other).asRight
    }
  }

  implicit val circeEncoder: Encoder[Line] = Encoder.instance {
    case s: SalesItemLine => s.asJson
    case d: DiscountLine => d.asJson
    case _ => Json.Null
  }
}

case class SalesItemLine(
                          //id: Option[String],
                          LineNum: Option[Int],
                          Description: Option[String],
                          Amount: Double,
                          DetailType: DetailType,
                          SalesItemLineDetail: SalesItemLineDetail,

                          //subTotalLineDetail: Option[SubTotalLineDetail]
                        ) extends Line

object SalesItemLine {
  implicit val encoder: Encoder[SalesItemLine] = deriveEncoder
  implicit val decoder: Decoder[SalesItemLine] = deriveDecoder
}

case class DiscountLine(
                         Amount: Double,
                         DetailType: DetailType,
                         DiscountLineDetail: DiscountLineDetail
                       ) extends Line

object DiscountLine {
  def forAmount(amount: Double): DiscountLine =
    DiscountLine(amount, DetailType.DiscountLineDetail, DiscountLineDetail(DiscountAccountRef = AccountRef(value = "57".some)))

  implicit val encoder: Encoder[DiscountLine] = deriveEncoder
  implicit val decoder: Decoder[DiscountLine] = deriveDecoder
}

case class DiscountLineDetail(DiscountAccountRef: AccountRef)

object DiscountLineDetail {
  implicit val encoder: Encoder[DiscountLineDetail] = deriveEncoder
  implicit val decoder: Decoder[DiscountLineDetail] = deriveDecoder
}

case class SalesItemLineDetail(
                                ItemRef: Option[ItemRef],
                                UnitPrice: Option[Double],
                                Qty: Option[Double],
                                ItemAccountRef: Option[ItemAccountRef],
                                //                                TaxCodeRef: Option[TaxCodeRef],
                                //                                TaxClassificationRef: Option[TaxClassificationRef]
                                DiscountAmt: Option[Double]
                              )

object SalesItemLineDetail {
  implicit val encoder: Encoder[SalesItemLineDetail] = deriveEncoder
  implicit val decoder: Decoder[SalesItemLineDetail] = deriveDecoder
}

case class ItemRef(
                    value: String,
                    name: String
                  )

object ItemRef {
  implicit val encoder: Encoder[ItemRef] = deriveEncoder
  implicit val decoder: Decoder[ItemRef] = deriveDecoder
}

case class ItemAccountRef(
                           value: String,
                           name: String
                         )

object ItemAccountRef {
  implicit val encoder: Encoder[ItemAccountRef] = deriveEncoder
  implicit val decoder: Decoder[ItemAccountRef] = deriveDecoder
}

case class TaxCodeRef(value: String)

case class TaxClassificationRef(value: String)

case class SubTotalLineDetail()

case class TxnTaxDetail(
                         // TxnTaxCodeRef: Option[TxnTaxCodeRef],
                         //TotalTax: Option[Double],
                         TaxLine: List[TaxLine]
                       )

object TxnTaxDetail {
  implicit val encoder: Encoder[TxnTaxDetail] = deriveEncoder
  implicit val decoder: Decoder[TxnTaxDetail] = deriveDecoder
}

case class TxnTaxCodeRef(value: String)

case class TaxLine(
                    TaxLineDetail: TaxLineDetail,
                    DetailType: String = "TaxLineDetail"
                  )

object TaxLine {
  implicit val encoder: Encoder[TaxLine] = deriveEncoder
  implicit val decoder: Decoder[TaxLine] = deriveDecoder
}

case class TaxLineDetail(
                          TaxRateRef: TaxRateRef,
                          //                          PercentBased: Option[Boolean],
                          //                          TaxPercent: Option [Double],
                          //                          NetAmountTaxable: Option[Double],
                          //                          Amount: Option[Double]
                        )

object TaxLineDetail {

  implicit val encoder: Encoder[TaxLineDetail] = deriveEncoder
  implicit val decoder: Decoder[TaxLineDetail] = deriveDecoder
}

case class TaxRateRef(value: String)

object TaxRateRef {

  implicit val encoder: Encoder[TaxRateRef] = deriveEncoder
  implicit val decoder: Decoder[TaxRateRef] = deriveDecoder
}

case class CustomerMemo(value: String)

case class SalesTermRef(
                         value: String,
                         name: String
                       )

case class BillEmail(Address: String)

object BillEmail {

  implicit val encoder: Encoder[BillEmail] = deriveEncoder
  implicit val decoder: Decoder[BillEmail] = deriveDecoder
}

case class TaxExemptionRef()

/*enum DetailType {
  case SalesItemLineDetail
}*/


sealed abstract class DetailType(override val entryName: String) extends EnumEntry

object DetailType extends Enum[DetailType] with CirceEnum[DetailType] {
  case object SalesItemLineDetail extends DetailType("SalesItemLineDetail")

  case object DiscountLineDetail extends DetailType("DiscountLineDetail")

  case class Other(value: String) extends DetailType(value)

  override def values: IndexedSeq[DetailType] = findValues

  override implicit val circeDecoder: Decoder[DetailType] = safeEnumCirceDecoder(DetailType, Other.apply)
}

object Invoice {
  def create(
              docNumber: DocNumber,
              line: List[Line],
              txnTaxDetail: TxnTaxDetail,
              customerRef: CustomerRef,
              dueDate: Option[LocalDate],
              clientEmail: Option[BillEmail],
              txnDate: Option[LocalDate]
            ): Invoice = Invoice(
    Id = None,
    Line = line,
    DocNumber = docNumber,
    TxnTaxDetail = txnTaxDetail,
    CustomerRef = customerRef,
    DueDate = dueDate,
    BillEmail = clientEmail,
    TxnDate = txnDate,
    SyncToken = None
  )

  implicit val encoder: Encoder[Invoice] = deriveEncoder
  implicit val decoder: Decoder[Invoice] = deriveDecoder

  @newtype case class InvoiceId(value: String)

  object InvoiceId {
    implicit val decoder: Decoder[InvoiceId] = (c: HCursor) => c.as[String].map(InvoiceId.apply)
    implicit val encoder: Encoder[InvoiceId] = (a: InvoiceId) => Json.fromString(a.value)

  }

  @newtype case class DocNumber(value: String) {
    def withMarker(marker: String): DocNumber = DocNumber(value.prependedAll(marker))
  }

  object DocNumber {
    implicit val decoder: Decoder[DocNumber] = (c: HCursor) => c.as[String].map(DocNumber.apply)
    implicit val encoder: Encoder[DocNumber] = (a: DocNumber) => Json.fromString(a.value)
  }
}

case class InvoiceResponse(Invoice: Invoice, time: ZonedDateTime)

object InvoiceResponse {
  implicit val encoder: Encoder[InvoiceResponse] = deriveEncoder
  implicit val decoder: Decoder[InvoiceResponse] = deriveDecoder

}

case class InvoiceQueryResponse(QueryResponse: QueryResponse)

object InvoiceQueryResponse {
  case class QueryResponse(Invoice:List[Invoice])

  implicit val qrDecoder: Decoder[QueryResponse] = deriveDecoder
  implicit val qrEncoder: Encoder[QueryResponse] = deriveEncoder

  implicit val decoder: Decoder[InvoiceQueryResponse] = deriveDecoder
  implicit val encoder: Encoder[InvoiceQueryResponse] = deriveEncoder

}
