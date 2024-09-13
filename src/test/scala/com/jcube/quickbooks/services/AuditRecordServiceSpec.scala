package com.jcube.quickbooks.services

import cats.effect.IO
import com.github.tomakehurst.wiremock.client.WireMock
import com.github.tomakehurst.wiremock.client.WireMock.{equalToJson, okJson, urlEqualTo}
import com.jcube.quickbooks.InvoiceCsvLogger
import com.jcube.quickbooks.model.Config
import com.jcube.quickbooks.model.audit.AuditRequest
import com.jcube.quickbooks.model.audit.AuditRequest.AuditRequestOffset.Zero
import com.jcube.quickbooks.model.audit.AuditRequest.EventType.DELETE
import com.jcube.quickbooks.model.audit.AuditRequest.{AuditRequestOffset, DateRange}
import com.jcube.quickbooks.model.audit.What.AuditId
import com.jcube.quickbooks.services.Resources.{deletedSingleAuditJson, singleAuditJson}
import io.circe.syntax.EncoderOps
import org.scalatest.OptionValues.convertOptionToValuable
import org.scalatest.matchers.must.Matchers.be

import java.time.ZonedDateTime

class AuditRecordServiceSpec extends AsyncUnitSpec with WireMockSupport {

  "AuditRecordService" should "successfully fetch auditRecords of a Deleted invoice" in {

    val dateRange = DateRange(ZonedDateTime.parse("2024-05-03T04:00:00.000Z"), ZonedDateTime.parse("2024-05-05T03:59:59.000Z"))

    val cfg = config.copy(dateRange = dateRange)

    wireMockServer.stubFor(
      WireMock.post(urlEqualTo("/"))
        .withRequestBody(equalToJson(AuditRequest.forRange(cfg, dateRange, AuditRequestOffset(0), DELETE).asJson.noSpaces))
        .willReturn(okJson(deletedSingleAuditJson)))

    wireMockServer.stubFor(
      WireMock.post(urlEqualTo("/"))
        .withRequestBody(equalToJson(AuditRequest.forId(cfg, AuditId("32371"), dateRange.upperBound).asJson.noSpaces))
        .willReturn(okJson(singleAuditJson)))
    val logger = mock[InvoiceCsvLogger[IO]]

    val service = AuditRecordService[IO](cfg, logger)

    {
      for {
        ids <- service.getDeletedRecordIds(offset = Zero)
        record <- service.getDeletedRecord(ids.auditIds.head, dateRange.upperBound)
      } yield record
    }.asserting { maybeRecord =>
      maybeRecord.value.logs should not be empty
    }
  }

  it should "fetch a real deleted invoice" in {
    val cfg = Config.load().value
    val logger = mock[InvoiceCsvLogger[IO]]

    AuditRecordService[IO](cfg, logger).getDeletedRecord(AuditId("14828"), ZonedDateTime.now()).asserting { rec =>
      rec.value.logs.size shouldBe 6
    }
  }
}
