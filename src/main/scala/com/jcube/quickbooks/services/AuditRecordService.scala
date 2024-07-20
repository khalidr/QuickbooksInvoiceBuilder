package com.jcube.quickbooks.services

import com.jcube.quickbooks.model.audit.AuditRecords
import com.jcube.quickbooks.services.AuditRecordService.DateRange

import java.time.ZonedDateTime

trait AuditRecordService[F[_]] {
def get(range: DateRange): F[AuditRecords]
}

object AuditRecordService {
  case class DateRange(lowerBound: ZonedDateTime, upperBound: ZonedDateTime)
}
