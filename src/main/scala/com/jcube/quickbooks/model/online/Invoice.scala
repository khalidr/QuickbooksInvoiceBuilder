package com.jcube.quickbooks.model.online


import cats.implicits.catsSyntaxOptionId
import com.jcube.quickbooks.model.online.Invoice.{DocNumber, InvoiceId}
import enumeratum._
import io.circe.{Decoder, Encoder, HCursor, Json}
import io.estatico.newtype.macros.newtype

import java.time.LocalDate

case class InvoiceQueryResponse(
                                 invoice: List[Invoice],
                                 startPosition: Int,
                                 maxResults: Int,
                                 totalCount: Int
                               )

case class Invoice(
                    //                    allowIPNPayment: Boolean,
                    //                    allowOnlinePayment: Boolean,
                    //                    allowOnlineCreditCardPayment: Boolean,
                    //                    allowOnlineACHPayment: Boolean,
                    //                    domain: String,
                    //                    sparse: Boolean,
                    //                    id: String,
                    //                    syncToken: String,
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


case class Line(
                 //id: Option[String],
                 LineNum: Option[Int],
                 Description: Option[String],
                 Amount: Double,
                 DetailType: DetailType,
                 SalesItemLineDetail: SalesItemLineDetail,
                 //subTotalLineDetail: Option[SubTotalLineDetail]
               )

case class SalesItemLineDetail(
                                ItemRef: Option[ItemRef],
                                UnitPrice: Option[Double],
                                Qty: Option[Double],
                                ItemAccountRef: Option[ItemAccountRef],
                                //                                TaxCodeRef: Option[TaxCodeRef],
                                //                                TaxClassificationRef: Option[TaxClassificationRef]
                              )

case class ItemRef(
                    value: String,
                    name: String
                  )

case class ItemAccountRef(
                           value: String,
                           name: String
                         )

case class TaxCodeRef(value: String)

case class TaxClassificationRef(value: String)

case class SubTotalLineDetail()

case class TxnTaxDetail(
                         // TxnTaxCodeRef: Option[TxnTaxCodeRef],
                         //TotalTax: Option[Double],
                         TaxLine: List[TaxLine]
                       )

case class TxnTaxCodeRef(value: String)

case class TaxLine(
                    TaxLineDetail: TaxLineDetail,
                    DetailType: String = "TaxLineDetail"
                  )

case class TaxLineDetail(
                          TaxRateRef: TaxRateRef,
                          //                          PercentBased: Option[Boolean],
                          //                          TaxPercent: Option [Double],
                          //                          NetAmountTaxable: Option[Double],
                          //                          Amount: Option[Double]
                        )

case class TaxRateRef(value: String)

case class CustomerMemo(value: String)

case class SalesTermRef(
                         value: String,
                         name: String
                       )

case class BillEmail(address: String)

case class TaxExemptionRef()

/*enum DetailType {
  case SalesItemLineDetail
}*/


sealed trait DetailType extends EnumEntry

object DetailType extends Enum[DetailType] with CirceEnum[DetailType] {
  case object SalesItemLineDetail extends DetailType

  override def values: IndexedSeq[DetailType] = findValues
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
    TxnDate = txnDate
  )

  @newtype case class InvoiceId(value: String)

  object InvoiceId {
    implicit val decoder: Decoder[InvoiceId] = (c: HCursor) => c.as[String].map(InvoiceId.apply)
    implicit val encoder: Encoder[InvoiceId] = (a: InvoiceId) => Json.fromString(a.value)

  }

  @newtype case class DocNumber(value: String)

  object DocNumber {
    implicit val decoder: Decoder[DocNumber] = (c: HCursor) => c.as[String].map(DocNumber.apply)
    implicit val encoder: Encoder[DocNumber] = (a: DocNumber) => Json.fromString(a.value)
  }
}
