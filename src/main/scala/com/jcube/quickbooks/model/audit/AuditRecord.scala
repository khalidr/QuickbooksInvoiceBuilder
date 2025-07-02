package com.jcube.quickbooks.model.audit

import cats.implicits.catsSyntaxOptionId
import com.jcube.quickbooks.model.audit.AuditRequest.EventType
import com.jcube.quickbooks.model.audit.Transaction.CustomerId
import com.jcube.quickbooks.model.audit.What.AuditId
import com.jcube.quickbooks.model.online.CustomerRef
import com.jcube.quickbooks.model.{TaxCodeId, TaxRateId, safeEnumCirceDecoder}
import enumeratum._
import io.circe.generic.semiauto.{deriveDecoder, deriveEncoder}
import io.circe.{Decoder, Encoder, HCursor, Json}
import io.estatico.newtype.macros.newtype

import java.time.format.DateTimeFormatter
import java.time.{LocalDate, LocalDateTime, ZonedDateTime}


case class Metadata(
//                     auditId: String,
//                     createdByUserId: String,
//                     monolithTransactionChunked: Boolean,
                     //auditDateTime: String,
                     created: ZonedDateTime,
//                     modifiedByAppId: String,
                     //modified: String,
//                     clusterId: Int,
//                     createdByAppId: String,
//                     modifiedByUserId: String,
//                     csn: String
                   )

object Metadata {
  implicit val decoder: Decoder[Metadata] = deriveDecoder
  implicit val encoder: Encoder[Metadata] = deriveEncoder
}

case class ExchangeRate(
                         `type`: String,
                         value: Double
                       )

object ExchangeRate {
  implicit val decoder: Decoder[ExchangeRate] = deriveDecoder
  implicit val encoder: Encoder[ExchangeRate] = deriveEncoder
}

case class Currency(
                     currencyType: String,
                     exchangeRate: ExchangeRate
                   )

object Currency {
  implicit val decoder: Decoder[Currency] = deriveDecoder
  implicit val encoder: Encoder[Currency] = deriveEncoder
}

case class ExternalTransactionReference(
                                         sequence: Int,
                                         externalTransactionStore: String,
                                         externalTransactionId: String,
                                         transactionId: String,
                                         createDateTime: String
                                       )

case class JournalEntryInfo(
                             isAdjusting: Boolean
                           )

case class OfxMatchInformation(
                                ofxTransactionId: String,
                                matchAmount: Double,
                                matchMode: String
                              )


case class Rate(`type`: RateType, value: Double)

object Rate {
  implicit val encoder: Encoder[Rate] = deriveEncoder
}

case class Line(
                 homeAmount: Option[Double],
                 //deferred: Boolean,
                 homeCostAmount: Option[Double],
                 isModifiedInClosedPeriod: Boolean,
                 remainingAmount: Option[Double],
                 customExtensionValues: Option[List[String]],
                 otherAccountId: Option[String],
                 inclusiveAmount: Option[Double],
                 //currency: Currency,
                 id: Option[String],
                 //subTotalAmount: Double,
                 amount: Option[Double],
                 //netAmount: Double,
                 //costAmount: Double,
                 clearState: Option[String],
                 //transactionId: String,
                 //specialTaxOpenBalance: Double,
                 sequence: Int,
                 accountId: Option[String],
                 //ofxMatchInformation: Option[OfxMatchInformation],
                 lineOrder: Int,
                 userEnteredAmount: Option[Double],
                 userEnteredHomeAmount: Option[Double],
                 //isInventoryCostingLine: Boolean,
                 //taxOverrideDeltaAmount: Double,
                 //lastModified: String,
                 //taxAmount: Double,
                 //isForexGainLossLine: Boolean,
                taxCodeId: Option[TaxCodeId],
                 openBalance: Option[Double],
                 `type`: Option[TransactionLineType],
                 productId: Option[String],
                 quantity: Option[Double],
                 rate: Option[Rate],
                 detailType: Option[DetailType],
                 itemRateType: Option[String],
                 description: Option[String],
                 taxRateId: Option[TaxRateId],
                 customerId: CustomerId,
                 accountReceivablePaidState: Option[String]
               )

object Line {
  //implicit val decoder: Decoder[Line] = deriveDecoder
  import enumeratum.CirceEnum

  implicit val rateEncoder: Encoder[Rate] = deriveEncoder
  implicit val encoder: Encoder[Line] = deriveEncoder
}

case class Transaction(
                        date: Option[LocalDate],
                        //                        homeAmount: Double,
                        //                        homeCostAmount: Option[Double],
                        metadata: Option[Metadata],
                        //                        //  addresses: List[String],
                        //                        customFields: List[String],
                        //                        tagIds: List[String],
                        //                        shippingInfo: Map[String, String],
                        //                        externalTransactionReferences: List[ExternalTransactionReference],
                        `type`: Option[TransactionType],
                        //                        isModifiedInClosedPeriod: Boolean,
                        balance: Double,
                        //                        purchaseOrderInfo: Map[String, String],
                        //                        journalEntryInfo: JournalEntryInfo,
                        //                        currency: Currency,
                        //                        estimateInfo: Map[String, String],
                        //                        voided: Boolean,
                        id: String,
                        //                        sourceEntityVersion: Int,
                        lines: List[Line],
                        //                        merchantAccountServiceInfo: Map[String, Double],
                        //                        amount: Double,
                        //                        deliveryInfo: Map[String, String],
                        //                        //netAmount: Double,
                        //                        //approval: Map[String, String],
                        //                        active: Boolean,
                        //                        //costAmount: Double,
                        //                        nonPostingTransactionInfo: Map[String, String],
                        //                        version: Int,
                        //                        accountId: String,
                        //                        companyId: String,
                        //                        customFieldValues: List[String],
                        //                        exceptionFlag: Boolean,
                        //                        lastModified: String,
                        //                        indirectTaxInfo: Map[String, Double],
                        referenceNumber: Option[String],
                        dueDate: Option[LocalDate],
                        email: Option[String],
                        contactId: CustomerId,
                        links: Option[Links]
                      )

object Transaction {
  @newtype case class CustomerId(value: String)

  object CustomerId {
    implicit val decoder: Decoder[CustomerId] = (c: HCursor) => c.as[String].map(CustomerId.apply)
    implicit val encoder: Encoder[CustomerId] = (a: CustomerId) => Json.fromString(a.value)


    def fromCustomerRef(customerRef: CustomerRef): CustomerId = CustomerId(customerRef.value)
  }
}

case class Links(paymentLinks: List[PaymentLink])

case class PaymentLink(
                        amount: Double,
                                                linkId: String,
                                                linkType: String,
                                                id: String,
                        transactionId: String,
                        //                        transactionSequence: Int,
                        //                        createDateTime: LocalDateTime,
                        sourceColumn: String
                      )

object PaymentLink {
  val PaymentSourceColumn = "PAYMENT"

  implicit val encoder: Encoder[PaymentLink] = deriveEncoder
}

case class AdditionalInfo(
                           firmId: String,
                           firmName: String,
                           rethink: Boolean,
                           accountantName: String
                         )

object AdditionalInfo {
  implicit val decoder: Decoder[AdditionalInfo] = deriveDecoder
}

case class Entity(
                   //AGENT_ID: Option[String],
                   //TX_TYPE_ID: String,
                   //LIST_TYPE_ID: String,
                   //USER_ID: Option[String],
                   //                   TX_AMOUNT: String,
                   TRANSACTION: Option[Transaction],
                   //                   ADDITIONAL_INFO: Json,
                   //                   AUDIT_ID: String,
                   //                   CONTEXT_INFORMATION: Json,
                   //                   ACTION_TYPE_ID: String,
                   ELEMENTID: String,
                   //                   TX_CURRENCY_TYPE: String,
                   TX_DATE: Option[LocalDate],
                   //                   op_type: String,
                   AUDIT_DATE_TIME: LocalDateTime,
                   //                   TX_ACCOUNT: String,
                   //                   LAST_MODIFIED_UTC: String,
                   //                   COMPANY_ID: String,
                   TX_NAME: Option[String],
                   DOC_NUM: Option[String]
                 )

case class What(
                 defaultEventDescription: String,
                 entity: Entity,
                 entityType: String,
                 eventType: Option[EventType],
                 extractedFields: Map[String, String],
                 groupEventType: String,
                 id: AuditId,
                 version: String,
                 realmId: String,
                 intuitTid: String,
                 isGroup: Boolean,
                 idempotenceKey: String,
                 documentIsComplete: String
               )

object What {
  @newtype case class AuditId(value: String)

  implicit val auditIdDecoder: Decoder[AuditId] = (c: HCursor) => c.as[String].map(AuditId.apply)
  implicit val auditIdEncoder: Encoder[AuditId] = (a: AuditId) => Json.fromString(a.value)
}

case class When(
                 createdDate: ZonedDateTime,
                 updatedDate: ZonedDateTime
               )

case class Where(
                  deviceId: String,
                  ipAddress: String,
                  userAgent: String
                )

case class Who(
                userId: Option[String],
                accountant: Json
              )

case class AuditRecord(
                        what: What,
                        when: When,
                        where: Where,
                        who: Who
                      )

case class PageInfo(totalLogs: Int, startIndex: Int, size: Int)

case class AuditRecords(logs: List[AuditRecord], pageInfo: PageInfo)

sealed trait TransactionLineType extends EnumEntry

object TransactionLineType extends Enum[TransactionLineType] with CirceEnum[TransactionLineType] {
  case object PRODUCT extends TransactionLineType

  case class Other(value: String) extends TransactionLineType

  override implicit val circeDecoder: Decoder[TransactionLineType] = safeEnumCirceDecoder(TransactionLineType, Other.apply)
  val values: IndexedSeq[TransactionLineType] = findValues
}

sealed trait DetailType extends EnumEntry

object DetailType extends Enum[DetailType] with CirceEnum[DetailType] {
  case object TAX extends DetailType

  case object DISCOUNT extends DetailType

  case class Other(value: String) extends DetailType

  override implicit val circeDecoder: Decoder[DetailType] = safeEnumCirceDecoder(DetailType, Other.apply)

  override def values: IndexedSeq[DetailType] = findValues
}

sealed trait RateType extends EnumEntry

object RateType extends Enum[RateType] with CirceEnum[RateType] {
  case object PERCENTAGE extends RateType

  case object ABSOLUTE extends RateType

  case class Other(value: String) extends RateType

  override def values: IndexedSeq[RateType] = findValues

  override implicit val circeDecoder: Decoder[RateType] = safeEnumCirceDecoder(RateType, Other.apply)
}

//sealed trait ItemRateType extends EnumEntry
//
//object ItemRateType extends Enum[ItemRateType] with CirceEnum[ItemRateType] {
//  case object PER_QTY_RATE extends ItemRateType
//
//  override def values: IndexedSeq[ItemRateType] = findValues
//}

sealed trait TransactionType extends EnumEntry

object TransactionType extends Enum[TransactionType] with CirceEnum[TransactionType] {

  case object INVOICE extends TransactionType

  case object RECEIVED_PAYMENT extends TransactionType

  case class Other(value: String) extends TransactionType

  override def values: IndexedSeq[TransactionType] = findValues

  override implicit val circeDecoder: Decoder[TransactionType] = safeEnumCirceDecoder(TransactionType, Other.apply)
}

//sealed trait AccountsReceivablePaidState extends EnumEntry
//
//object AccountsReceivablePaidState extends Enum[AccountsReceivablePaidState] with CirceEnum[AccountsReceivablePaidState] {
//  case object NEEDS_TO_BE extends AccountsReceivablePaidState
//
//  case object HAS_BEEN extends AccountsReceivablePaidState
//
//  override def values: IndexedSeq[AccountsReceivablePaidState] = findValues
//}


object AuditRecords {

  def toAuditIds(records: AuditRecords): AuditIds = AuditIds(records.pageInfo.some, records.logs.map(_.what.id))

  import cats.implicits._
  import io.circe.generic.auto._

  val auditRecordsWithTransactionsDecoder: Decoder[AuditRecords] = {
    (c: HCursor) =>
      for {
        logs <- c.downField("logs").as[List[Json]]
        pageInfo <- c.downField("pageInfo").as[PageInfo]
        onlyTransactions = logs.filter { js => (js \\ "TRANSACTION").nonEmpty }
        auditRecords <- onlyTransactions.map(_.as[AuditRecord]).sequence
      } yield AuditRecords(auditRecords, pageInfo)
  }

  private val dateTimeFormatter: DateTimeFormatter = DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm:ss")

  implicit val localDateDecoder: Decoder[LocalDate] = (c: HCursor) => {
    c.as[LocalDate](Decoder.decodeLocalDate) match {
      case r: Right[_, _] => r
      case Left(_) =>
        c.as[String].map { str =>
          LocalDateTime.parse(str, dateTimeFormatter).toLocalDate
        }
    }
  }

  implicit val localDateTimeDecoder: Decoder[LocalDateTime] = (c: HCursor) => {
    c.as[LocalDateTime](Decoder.decodeLocalDateTime) match {
      case r: Right[_, _] => r
      case Left(_) =>
        c.as[String].map { str =>
          LocalDateTime.parse(str, dateTimeFormatter)
        }
    }
  }

  implicit val decoder: Decoder[AuditRecords] = deriveDecoder


  implicit val paymentLinkEncoder: Encoder[PaymentLink] = deriveEncoder
  implicit val linksEncoder: Encoder[Links] = deriveEncoder
  implicit val transactionEncoder: Encoder[Transaction] = deriveEncoder
  implicit val entityEncoder: Encoder[Entity] = deriveEncoder
  implicit val whatEncoder: Encoder[What] = deriveEncoder
  implicit val whenEncoder: Encoder[When] = deriveEncoder
  implicit val whereEncoder: Encoder[Where] = deriveEncoder
  implicit val whoEncoder: Encoder[Who] = deriveEncoder
  implicit val auditRecordEncoder: Encoder[AuditRecord] = deriveEncoder
  implicit val pageInfoEncoder: Encoder[PageInfo] = deriveEncoder
  implicit val encoder: Encoder[AuditRecords] = {
    deriveEncoder[AuditRecords]

  }
}

case class AuditIds(pageInfo: Option[PageInfo], auditIds: List[AuditId])

object AuditIds {
  def forIds(ids: List[AuditId]): AuditIds = AuditIds(None, ids)
}
