package com.jcube.quickbooks.services

import cats.effect.IO
import com.github.tomakehurst.wiremock.client.WireMock
import com.github.tomakehurst.wiremock.client.WireMock.{equalToJson, okJson, urlEqualTo}
import com.jcube.quickbooks.model.Config
import com.jcube.quickbooks.model.audit.AuditRequest
import com.jcube.quickbooks.model.audit.AuditRequest.AuditRequestOffset.Zero
import com.jcube.quickbooks.model.audit.AuditRequest.EventType.DELETE
import com.jcube.quickbooks.model.audit.AuditRequest.{AuditRequestOffset, DateRange}
import com.jcube.quickbooks.model.audit.What.AuditId
import com.jcube.quickbooks.services.Resources.{deletedSingleAuditJson, singleAuditJson}
import io.circe.syntax.EncoderOps

import java.time.ZonedDateTime

class AuditRecordServiceSpec extends AsyncUnitSpec with WireMockSupport {

  "AuditRecordService" should "successfully fetch auditRecords of a Deleted invoice" in {

    val dateRange = DateRange(ZonedDateTime.parse("2024-05-03T04:00:00.000Z"), ZonedDateTime.parse("2024-05-05T03:59:59.000Z"))

    wireMockServer.stubFor(
      WireMock.post(urlEqualTo("/"))
        .withRequestBody(equalToJson(AuditRequest.forRange(config, dateRange, AuditRequestOffset(0), DELETE).asJson.noSpaces))
        .willReturn(okJson(deletedSingleAuditJson)))

    wireMockServer.stubFor(
      WireMock.post(urlEqualTo("/"))
        .withRequestBody(equalToJson(AuditRequest.forId(config, AuditId("32371"), dateRange.upperBound).asJson.noSpaces))
        .willReturn(okJson(singleAuditJson)))


    val service = AuditRecordService[IO](config)

    {
      for {
        ids <- service.getDeletedRecordIds(dateRange, Zero)
        record <- service.getDeletedRecord(ids.auditIds.head, dateRange.upperBound)
      } yield record
    }.asserting { maybeRecord =>
      maybeRecord.logs should not be empty
    }
  }

  it should "fetch a real deleted invoice" in {
    val cfg = Config.load().value

    AuditRecordService[IO](cfg).getDeletedRecord(AuditId("14828"), ZonedDateTime.now()).asserting { rec =>
      rec.logs.size shouldBe 6
    }
  }
}
