package com.jcube.quickbooks.services

import cats.effect.IO
import com.jcube.quickbooks.model.Config
import com.jcube.quickbooks.model.audit.AuditRequest.{AuditRequestOffset, DateRange}
import sttp.model.Uri

import java.time.ZonedDateTime

class AuditRecordServiceSpc extends AsyncUnitSpec with WireMockSupport {

  "AuditRecordService" should "successfully fetch audit records" in {

    val cfg = Config.load().value.copy(auditUrl = Uri.parse("https://audit.api.intuit.com/v1/audit/logs").value)

    val dateRange  = DateRange(ZonedDateTime.parse("2024-05-03T04:00:00.000Z"), ZonedDateTime.parse("2024-05-05T03:59:59.000Z"))
    val offset = AuditRequestOffset(0)
    AuditRecordService[IO](cfg).get(dateRange, offset)
      .asserting {records =>
        records.logs should not be empty
      }

  }

}
