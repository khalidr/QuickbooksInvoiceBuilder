package com.jcube.quickbooks.services

import cats.effect.IO
import com.jcube.quickbooks.model.Config
import com.jcube.quickbooks.model.Config.BatchSize
import com.jcube.quickbooks.model.audit.{AuditRequest, PageInfo}
import com.jcube.quickbooks.reporting.InvoiceCsvLogger
import org.scalatest.Assertion

import java.util.concurrent.atomic.AtomicInteger

class InvoiceETLSpec extends AsyncUnitSpec {

  "InvoiceETL" should "fetch all pages of AuditRecords" in {
    assertETL(100) >> assertETL(103) >> assertETL(1) >> assertETL(0)
  }

  private def assertETL(total: Int): IO[Assertion] = {
    val unprocessedAuditRecords: AtomicInteger = new AtomicInteger(total)
    val batchSize = BatchSize(10)
    val config = Config.load().value.copy(batchSize = batchSize)

    // updated after each invocation of run()
    var pageInfo = PageInfo(total, 0, config.batchSize.value)

    val etl = new DateRangeInterpreter[IO](
      config,
      mock[ItemService[IO]],
      mock[AccountService[IO]],
      mock[InvoiceService[IO]],
      mock[AuditRecordService[IO]],
      mock[TaxCodeService[IO]],
      mock[TaxRateService[IO]],
      mock[InvoiceCsvLogger[IO]]) {

      override protected def run(offset: AuditRequest.AuditRequestOffset): IO[PageInfo] = {
        val oldCount = unprocessedAuditRecords.get()
        val newUnprocessed = {
          if (oldCount - config.batchSize.value > 0)
            oldCount - config.batchSize.value
          else 0
        }
        unprocessedAuditRecords.set(newUnprocessed)

        pageInfo = pageInfo.copy(startIndex = pageInfo.startIndex + batchSize.value)
        IO.pure(pageInfo)
      }
    }

    etl.run().asserting { _ => unprocessedAuditRecords.get() shouldBe 0 }
  }
}
