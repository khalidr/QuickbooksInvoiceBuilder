package com.jcube.quickbooks.model.audit

import com.jcube.quickbooks.model.Config
import com.jcube.quickbooks.model.Config.RealmId
import io.circe.generic.semiauto.deriveEncoder
import io.circe.{Encoder, Json}
import io.estatico.newtype.macros.newtype

import java.time.ZonedDateTime

case class AuditRequest(
                         realmId: RealmId,
                         offset: Int,
                         pageSize: Int,
                         sortOrder: String,
                         fromDate: ZonedDateTime,
                         toDate: ZonedDateTime,
                         entities: List[String],
                         userIds: List[String],
                         entityId: String,
                         listTypeIds: List[String],
                         actionTypeIds: List[String],
                         eventTypes: List[String],
                         appAssetId: String,
                         onlyCompleteDocuments: Boolean,
                         exceptionToCloseBookDate: Boolean
                       )

object AuditRequest {
  implicit val realmIdEncoder: Encoder[RealmId] = (a: RealmId) => Json.fromString(a.value)
  implicit val encoder: Encoder.AsObject[AuditRequest] = deriveEncoder[AuditRequest]

  case class DateRange(lowerBound: ZonedDateTime, upperBound: ZonedDateTime)

  @newtype case class AuditRequestOffset(value: Int)

  def apply(config: Config, range: DateRange, offset: AuditRequestOffset): AuditRequest =
    new AuditRequest(
      realmId = config.realmId,
      offset = offset.value, pageSize = config.batchSize.value, sortOrder = "desc", fromDate = range.lowerBound, toDate = range.upperBound,
      entities = List("audit_info"), userIds = List.empty, entityId = "", listTypeIds = List.empty, actionTypeIds = List.empty,
      eventTypes = List("EDIT", "ADD"), appAssetId = "", onlyCompleteDocuments = false, exceptionToCloseBookDate = false
    )
}
