package com.jcube.quickbooks.model.online


import io.circe.generic.semiauto._

import java.time.{LocalDate, ZonedDateTime}

case class QueryResponse(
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
                    docNumber: String,
//                    txnDate: String,
//                    currencyRef: CurrencyRef,
                    linkedTxn: List[LinkedTxn],
                    line: List[Line],
//                    txnTaxDetail: TxnTaxDetail,
                    customerRef: CustomerRef,
//                    customerMemo: Option[CustomerMemo],
//                    freeFormAddress: Boolean,
//                    salesTermRef: SalesTermRef,
                    dueDate: LocalDate,
//                    totalAmt: Double,
//                    applyTaxAfterDiscount: Boolean,
//                    printStatus: String,
//                    emailStatus: String,
                    billEmail: BillEmail,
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

case class LinkedTxn(
                      txnId: String,
                      txnType: String
                    )

case class Line(
                 //id: Option[String],
                 lineNum: Option[Int],
                 description: Option[String],
                 amount: Double,
                 detailType: DetailType,
                 salesItemLineDetail: SalesItemLineDetail,
                 //subTotalLineDetail: Option[SubTotalLineDetail]
               )

case class SalesItemLineDetail(
                                itemRef: Option[ItemRef],
                                unitPrice: Option[Double],
                                qty: Option[Double],
                                itemAccountRef: Option[ItemAccountRef],
                                taxCodeRef: Option[TaxCodeRef],
                                taxClassificationRef: Option[TaxClassificationRef]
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
                         txnTaxCodeRef: TxnTaxCodeRef,
                         totalTax: Double,
                         taxLine: List[TaxLine]
                       )

case class TxnTaxCodeRef(value: String)

case class TaxLine(
                    amount: Double,
                    detailType: String,
                    taxLineDetail: TaxLineDetail
                  )

case class TaxLineDetail(
                          taxRateRef: TaxRateRef,
                          percentBased: Boolean,
                          taxPercent: Double,
                          netAmountTaxable: Double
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

import enumeratum._
sealed trait DetailType extends EnumEntry

object DetailType extends Enum[DetailType] with CirceEnum[DetailType] {
  case object SalesItemLineDetail extends DetailType

  override def values: IndexedSeq[DetailType] = findValues
}
