package com.jcube.quickbooks.services

import cats.effect.IO
import com.jcube.quickbooks.model.Config
import com.jcube.quickbooks.model.Config.BatchSize
import com.jcube.quickbooks.model.audit.AuditRequest.AuditRequestOffset
import com.jcube.quickbooks.model.audit.{AuditRequest, PageInfo}
import com.jcube.quickbooks.reporting.InvoiceCsvLogger
import org.mockito.ArgumentMatchers.any
import org.mockito.cats.IdiomaticMockitoCats
import org.scalatest.Assertion
import org.typelevel.log4cats.Logger

class DateRangeInterpreterSpec extends AsyncUnitSpec with IdiomaticMockitoCats{

  "InvoiceETL" should "fetch all pages of AuditRecords" in {
    assertETL(10) >> assertETL(103) >> assertETL(1)
  }

  private def assertETL(total: Int): IO[Assertion] = {
    val batchSize = BatchSize(5)
    val config = Config.load().value.copy(batchSize = batchSize)

    val mockRun: AuditRequestOffset => IO[PageInfo] = mock[AuditRequestOffset => IO[PageInfo]]
    val mockLogger = mock[Logger[IO]]
    val mockCsvLogger = mock[InvoiceCsvLogger[IO]]

    val etl = new DateRangeInterpreter[IO](
      config,
      mock[ItemService[IO]],
      mock[AccountService[IO]],
      mock[InvoiceService[IO]],
      mock[AuditRecordService[IO]],
      mock[TaxCodeService[IO]],
      mock[TaxRateService[IO]],
      mockCsvLogger) {

      override protected val logger: Logger[IO] = mockLogger

      override protected def run(offset: AuditRequest.AuditRequestOffset): IO[PageInfo] =
        mockRun(offset)
    }

    mockLogger.warn(any[String]) returns IO.unit
    mockLogger.debug(any[String]) returns IO.unit
    mockLogger.info(any[String]) returns IO.unit

    val pages = (0 until total by batchSize.value).map { startIndex =>
      val size = math.min(batchSize.value, total - startIndex)
      PageInfo(totalLogs = total, startIndex = startIndex, size = size)
    }

    pages.foreach { pageInfo =>
      mockRun.apply(AuditRequestOffset(pageInfo.startIndex)) returns IO.pure(pageInfo)
    }

    etl.run().asserting { _ =>
      pages.foreach { pageInfo =>
        mockRun.apply(AuditRequestOffset(pageInfo.startIndex)) wasCalled once
      }
      succeed
    }
  }
}
