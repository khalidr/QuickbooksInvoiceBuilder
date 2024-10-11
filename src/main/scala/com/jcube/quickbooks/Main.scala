package com.jcube.quickbooks

import cats.effect.{IO, IOApp}
import cats.implicits.{catsSyntaxApplicativeErrorId, catsSyntaxApplicativeId, toTraverseOps}
import cats.syntax.either._
import com.jcube.quickbooks.model.audit.What.AuditId
import com.jcube.quickbooks.model.online.Invoice.InvoiceId
import com.jcube.quickbooks.model.online.InvoiceIdWithAuditId
import com.jcube.quickbooks.model.{Config, GeneralError}
import com.jcube.quickbooks.reporting.{InvoiceCsvLogger, NoopInvoiceLogger, ParseInvoiceCsv}
import com.jcube.quickbooks.services.{AccountService, AuditRecordService, InvoiceETL, InvoiceService, ItemService, PaymentLinker, PaymentService, TaxCodeService, TaxRateService, UnappliedPaymentsProvider}
import io.circe.generic.auto._

import java.nio.file.Paths
import java.time.{LocalDate, Month, ZoneOffset}
import scala.io.Source
import scala.sys.exit
import scala.util.Using


object Main extends IOApp.Simple {

  private val includeInvoiceDates = None //DateRange(LocalDate.of(2014,Month.JANUARY, 1).atStartOfDay(ZoneOffset.UTC),  LocalDate.of(2014, Month.DECEMBER, 31).atStartOfDay(ZoneOffset.UTC)).some // 0
  //private val includeInvoiceDates = DateRange(LocalDate.of(2016,Month.JANUARY, 1).atStartOfDay(ZoneOffset.UTC),  LocalDate.of(2016, Month.DECEMBER, 31).atStartOfDay(ZoneOffset.UTC))

  override def run: IO[Unit] =
    for {
      config <- Config.load().liftTo[IO]
      accountSvc = AccountService[IO](config)
      itemSvc = ItemService[IO](config)
      invoiceSvc = InvoiceService[IO](config)
      csvLogger = InvoiceCsvLogger.create[IO]()
      taxCodeService = TaxCodeService[IO](config)
      taxRateService = TaxRateService[IO](config)
      auditService = AuditRecordService[IO](config, csvLogger)
      _ <- InvoiceETL.forDateRange(config, itemSvc, accountSvc, invoiceSvc, auditService, taxCodeService, taxRateService, csvLogger, includeInvoiceDates).run()
    } yield ()

}

object FromFileMain extends IOApp.Simple {

  println("Enter file path for deleted audit records:")
  private val pathStr = scala.io.StdIn.readLine()
  private val path = Paths.get(pathStr)

  if (!path.toFile.exists()) {
    println(s"file $path does not exist")
    exit()
  }

  override def run: IO[Unit] =
    for {
      config <- Config.load().liftTo[IO]
      accountSvc = AccountService[IO](config)
      itemSvc = ItemService[IO](config)
      invoiceSvc = InvoiceService[IO](config)
      csvLogger = InvoiceCsvLogger.create[IO]()
      auditService = AuditRecordService[IO](config, csvLogger)
      taxCodeService = TaxCodeService[IO](config)
      taxRateService = TaxRateService[IO](config)
      _ <- InvoiceETL.forDeletedInvoicesFromFile(
        path,
        config,
        itemSvc,
        accountSvc,
        invoiceSvc,
        auditService,
        taxCodeService,
        taxRateService,
        csvLogger
      ).run()
    } yield ()
}

object FromInvoiceCsv extends IOApp.Simple {

  println("Enter invoice csv file path:")
  private val pathStr = scala.io.StdIn.readLine()
  private val path = Paths.get(pathStr)

  if (!path.toFile.exists()) {
    println(s"file $path does not exist")
    exit()
  }

  override def run: IO[Unit] =
    for {
      config <- Config.load().liftTo[IO]
      accountSvc = AccountService[IO](config)
      itemSvc = ItemService[IO](config)
      invoiceSvc = InvoiceService[IO](config)
      csvLogger = InvoiceCsvLogger.create[IO]()
      auditService = AuditRecordService[IO](config, csvLogger)
      taxCodeService = TaxCodeService[IO](config)
      taxRateService = TaxRateService[IO](config)
      _ <- InvoiceETL.forInvoiceCsvFile(path, config, itemSvc, accountSvc, invoiceSvc, taxCodeService, taxRateService, auditService, csvLogger).run()
    } yield ()
}

object LinkPaymentsMain extends IOApp.Simple {
  println("Enter invoice csv file path:")
  private val pathStr = scala.io.StdIn.readLine()
  private val path = Paths.get(pathStr)

  if (!path.toFile.exists()) {
    println(s"file $path does not exist")
    exit()
  }

  private val invoiceIdsIO: IO[List[InvoiceIdWithAuditId]] =
    IO.fromEither(Either.catchNonFatal(Using.resource(Source.fromFile(path.toFile)) {
      _.getLines()
        .flatMap { line =>
          //"customer,auditRecord,docNumber,invoice,success,retry,errorMsg,timestamp"
          val lineArray = line.split(",")
          val successStr = lineArray(4)
          val invoiceIdString = lineArray(3)
          val auditIdString = lineArray(1)
          val isSuccess = java.lang.Boolean.valueOf(successStr.trim)

          if (isSuccess)
            Some(InvoiceIdWithAuditId(InvoiceId(invoiceIdString.trim), AuditId(auditIdString.trim)))
          else
            None

        }.toList
    }))

  override def run: IO[Unit] =
    for {
      config <- Config.load().liftTo[IO]
      reportLines <- ParseInvoiceCsv[IO](path)
      invoiceIdWithAuditId <-
        reportLines.traverse(line =>
          line.invoiceId.map(InvoiceIdWithAuditId(_, line.auditId).pure[IO])
            .getOrElse(GeneralError(s"Invoice Id for audit record ${line.auditId} not found.").raiseError[IO, InvoiceIdWithAuditId]) // should never happen
        )
      paymentService = PaymentService[IO](config)
      csvLogger = new NoopInvoiceLogger[IO]
      auditService = AuditRecordService[IO](config, csvLogger)
      paymentProvider = UnappliedPaymentsProvider(paymentService)
      paymentLinker = PaymentLinker(auditService, paymentService, paymentProvider)
      _ <- paymentLinker.linkToInvoices(invoiceIdWithAuditId)
    } yield ()
}
