package com.jcube.quickbooks.services

import cats.effect.IO
import com.jcube.quickbooks.model.Config
import com.jcube.quickbooks.model.Config.BatchSize
import com.jcube.quickbooks.model.audit.{AuditRequest, PageInfo}

import java.util.concurrent.atomic.AtomicInteger

class InvoiceETLSpec extends AsyncUnitSpec {

  "InvoiceETL" should "fetch all pages of AuditRecords" in {

    val total = 100
    val unprocessedAuditRecords = new AtomicInteger(total)
    val batchSize = BatchSize(10)
    val config = Config.load().value.copy(batchSize = batchSize)

    // updated after each invocation of run()
    var pageInfo = PageInfo(total, 0, config.batchSize.value)

    val etl = new InvoiceETLInterpreter[IO](
    config,
      mock[ItemService[IO]],
      mock[AccountService[IO]],
      mock[InvoiceService[IO]],
      mock[PaymentService[IO]],
      mock[AuditRecordService[IO]]) {

      override protected def run(offset: AuditRequest.AuditRequestOffset): IO[PageInfo] = {
        val oldCount = unprocessedAuditRecords.get()
        unprocessedAuditRecords.set(oldCount - config.batchSize.value)

        pageInfo = pageInfo.copy(startIndex = pageInfo.startIndex + batchSize.value)
        IO.pure(pageInfo)
      }
    }

    etl.run().asserting {_ => unprocessedAuditRecords.get() shouldBe 0}
  }

}
