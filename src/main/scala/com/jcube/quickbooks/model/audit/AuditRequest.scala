package com.jcube.quickbooks.model.audit

import cats.implicits.catsSyntaxOptionId
import com.jcube.quickbooks.model.Config.RealmId
import com.jcube.quickbooks.model.audit.AuditRequest.EventType
import com.jcube.quickbooks.model.audit.What.AuditId
import com.jcube.quickbooks.model.{Config, safeEnumCirceDecoder}
import enumeratum.{CirceEnum, Enum, EnumEntry}
import io.circe.generic.semiauto.deriveEncoder
import io.circe.{Decoder, Encoder, Json}
import io.estatico.newtype.macros.newtype

import java.time.format.DateTimeFormatter
import java.time.{Instant, ZoneOffset, ZonedDateTime}

case class AuditRequest(
                         realmId: RealmId,
                         offset: Int,
                         pageSize: Int,
                         sortOrder: String,
                         fromDate: ZonedDateTime,
                         toDate: ZonedDateTime,
                         entities: List[String],
                         userIds: List[String],
                         entityId: Option[AuditId],
                         listTypeIds: List[String],
                         actionTypeIds: List[String],
                         eventTypes: List[EventType],
                         appAssetId: String,
                         onlyCompleteDocuments: Boolean,
                         exceptionToCloseBookDate: Boolean
                       )

object AuditRequest {
  implicit val dateEncoder: Encoder[ZonedDateTime] = (a: ZonedDateTime) => Json.fromString(a.format(DateTimeFormatter.ISO_INSTANT))
  implicit val realmIdEncoder: Encoder[RealmId] = (a: RealmId) => Json.fromString(a.value)
  implicit val encoder: Encoder.AsObject[AuditRequest] = deriveEncoder[AuditRequest]

  case class DateRange(lowerBound: ZonedDateTime, upperBound: ZonedDateTime) {
    def dateIsIn(date: ZonedDateTime): Boolean =
      (lowerBound.isBefore(date) || lowerBound.isEqual(date)) && (upperBound.isAfter(date) || upperBound.isEqual(date))
  }

  @newtype case class AuditRequestOffset(value: Int)

  object AuditRequestOffset {
    val Zero: AuditRequestOffset = AuditRequestOffset(0)
  }

  /** fetches edits and adds for an audit id */
  def forId(config: Config, auditId: AuditId, until: ZonedDateTime): AuditRequest = {
    val range = DateRange(ZonedDateTime.ofInstant(Instant.ofEpochMilli(0), ZoneOffset.UTC), until)
    new AuditRequest(
      realmId = config.realmId,
      offset = 0, pageSize = config.batchSize.value, sortOrder = "desc", fromDate = range.lowerBound, toDate = range.upperBound,
      entities = List("audit_info", "audit_info_system"), userIds = List.empty, entityId = auditId.some, listTypeIds = List.empty, actionTypeIds = List.empty,
      eventTypes = List.empty, appAssetId = "", onlyCompleteDocuments = false, exceptionToCloseBookDate = false
    )
  }

  def forRange(config: Config, range: DateRange, offset: AuditRequestOffset, eventTypes: EventType*): AuditRequest =
    new AuditRequest(
      realmId = config.realmId,
      offset = offset.value, pageSize = config.batchSize.value, sortOrder = "desc", fromDate = range.lowerBound, toDate = range.upperBound,
      entities = List("audit_info"), userIds = List.empty, entityId = None, listTypeIds = List.empty, actionTypeIds = List.empty,
      eventTypes = eventTypes.toList, appAssetId = "", onlyCompleteDocuments = false, exceptionToCloseBookDate = false
    )

  sealed trait EventType extends EnumEntry

  object EventType extends Enum[EventType] with CirceEnum[EventType] {
    case object EDIT extends EventType

    case object ADD extends EventType

    case object DELETE extends EventType

    case class OTHER(value: String) extends EventType

    override implicit val circeDecoder: Decoder[EventType] = safeEnumCirceDecoder(EventType, OTHER.apply)

    override def values: IndexedSeq[EventType] = findValues
  }
}
