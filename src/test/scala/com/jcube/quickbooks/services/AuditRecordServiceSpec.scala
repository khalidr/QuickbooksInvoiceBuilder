package com.jcube.quickbooks.services

import cats.effect.IO
import com.jcube.quickbooks.model.Config
import com.jcube.quickbooks.model.audit.AuditRequest.AuditRequestOffset.Zero
import com.jcube.quickbooks.model.audit.AuditRequest.DateRange
import io.circe.generic.auto._
import sttp.model.Uri

import java.time.ZonedDateTime

class AuditRecordServiceSpec extends AsyncUnitSpec with WireMockSupport {

  val cfg: Config = config.copy(auditUrl = Uri.parse("https://audit.api.intuit.com/v1/audit/logs").value)

  "AuditRecordService" should "successfully fetch auditRecords of a Deleted invoice" in {

    val dateRange = DateRange(ZonedDateTime.parse("2024-05-03T04:00:00.000Z"), ZonedDateTime.parse("2024-05-05T03:59:59.000Z"))
    val service = AuditRecordService[IO](cfg)

    {
      for {
        ids <- service.getDeletedIds(dateRange, Zero)
        record <- service.getDeletedInvoice(ids.auditIds.head, ZonedDateTime.parse("2024-05-05T03:59:59.000Z"))
      } yield record
    }.asserting { maybeRecord =>
      maybeRecord.logs should not be empty
    }
  }
}
