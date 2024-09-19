package com.jcube.quickbooks

import cats.effect.{IO, IOApp}
import cats.syntax.either._
import com.jcube.quickbooks.model.Config
import com.jcube.quickbooks.model.audit.What.AuditId
import com.jcube.quickbooks.model.online.Invoice.InvoiceId
import com.jcube.quickbooks.model.online.InvoiceIdWithAuditId
import com.jcube.quickbooks.reporting.InvoiceCsvLogger
import com.jcube.quickbooks.services.{AccountService, AuditRecordService, InvoiceETL, InvoiceService, ItemService, PaymentLinker, PaymentService, UnappliedPaymentsProvider}
import io.circe.generic.auto._

import java.nio.file.Paths
import scala.io.Source
import scala.util.Using


object Main extends IOApp.Simple {

  override def run: IO[Unit] =
    for {
      config <- Config.load().liftTo[IO]
      accountSvc = AccountService[IO](config)
      itemSvc = ItemService[IO](config)
      invoiceSvc = InvoiceService[IO](config)
      csvLogger = InvoiceCsvLogger.create[IO]()
      auditService = AuditRecordService[IO](config, csvLogger)
      _ <- InvoiceETL.forDateRange(config, itemSvc, accountSvc, invoiceSvc, auditService, csvLogger).run()
    } yield ()

}

object FromFileMain extends IOApp.Simple {

  override def run: IO[Unit] =
    for {
      config <- Config.load().liftTo[IO]
      accountSvc = AccountService[IO](config)
      itemSvc = ItemService[IO](config)
      invoiceSvc = InvoiceService[IO](config)
      csvLogger = InvoiceCsvLogger.create[IO]()
      auditService = AuditRecordService[IO](config, csvLogger)
      _ <- InvoiceETL.forDeletedInvoicesFromFile(
        Paths.get("deleted_auditRecords_2000-05-03T04.00.00Z-2024-05-05T03.59.59Z.json"),
        config,
        itemSvc,
        accountSvc,
        invoiceSvc,
        auditService,
        csvLogger
      ).run()
    } yield ()
}

object FromInvoiceCsv extends IOApp.Simple {

  private val path = Paths.get("logs/invoices.csv")

  override def run: IO[Unit] =
    for {
      config <- Config.load().liftTo[IO]
      accountSvc = AccountService[IO](config)
      itemSvc = ItemService[IO](config)
      invoiceSvc = InvoiceService[IO](config)
      csvLogger = InvoiceCsvLogger.create[IO]()
      auditService = AuditRecordService[IO](config, csvLogger)
      _ <- InvoiceETL.forInvoiceCsvFile(path, config, itemSvc, accountSvc, invoiceSvc, auditService, csvLogger).run()
    } yield ()
}

object LinkPaymentsMain extends IOApp.Simple {
  private val invoiceIdsIO: IO[List[InvoiceIdWithAuditId]] =
    IO.fromEither(Either.catchNonFatal(Using.resource(Source.fromFile("logs/invoices.csv")) {
      _.getLines()
        .flatMap { line =>
          //customerId,auditId,docNumber,invoiceId,success,errorMsg,timestamp
          val Array(_, auditIdString, _, invoiceIdString, successStr, _, _) = line.split(",")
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
      invoiceIdWithAuditId <- invoiceIdsIO
      paymentService = PaymentService[IO](config)
      csvLogger = InvoiceCsvLogger.create[IO]()
      auditService = AuditRecordService[IO](config, csvLogger)
      paymentProvider = UnappliedPaymentsProvider(paymentService)
      paymentLinker = PaymentLinker(auditService, paymentService, paymentProvider)
      _ <- paymentLinker.linkToInvoices(invoiceIdWithAuditId)
    } yield ()
}
