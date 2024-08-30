package com.jcube.quickbooks

import cats.effect.{IO, IOApp}
import cats.syntax.either._
import com.jcube.quickbooks.model.Config
import com.jcube.quickbooks.model.audit.What.AuditId
import com.jcube.quickbooks.model.online.Invoice.InvoiceId
import com.jcube.quickbooks.model.online.InvoiceIdWithAuditId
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
      auditService = AuditRecordService[IO](config)
      _ <- InvoiceETL.forDateRange(config, itemSvc, accountSvc, invoiceSvc, auditService).run()
    } yield ()

}

object FromFileMain extends IOApp.Simple {

  override def run: IO[Unit] =
    for {
      config <- Config.load().liftTo[IO]
      accountSvc = AccountService[IO](config)
      itemSvc = ItemService[IO](config)
      invoiceSvc = InvoiceService[IO](config)
      auditService = AuditRecordService[IO](config)
      _ <- InvoiceETL.forDeletedInvoicesFromFile(
        Paths.get("deleted_auditRecords_2000-05-03T04.00.00Z-2024-05-05T03.59.59Z.json"),
        config,
        itemSvc,
        accountSvc,
        invoiceSvc,
        auditService,
      ).run()
    } yield ()
}

object LinkPaymentsMain extends IOApp.Simple {
  private val invoiceIdsIO: IO[List[InvoiceIdWithAuditId]] =
    IO.fromEither(Either.catchNonFatal(Using.resource(Source.fromFile("invoiceIds.log")) {
    _.getLines().map { line =>
      val Array(invoiceIdString, auditIdString) = line.split(",")
      InvoiceIdWithAuditId(InvoiceId(invoiceIdString.trim), AuditId(auditIdString.trim))
    }.toList
  }))

  override def run: IO[Unit] =
    for {
      config <- Config.load().liftTo[IO]
      invoiceIdWithAuditId <- invoiceIdsIO
      paymentService = PaymentService[IO](config)
      auditService = AuditRecordService[IO](config)
      paymentProvider = UnappliedPaymentsProvider(paymentService)
      paymentLinker = PaymentLinker(auditService, paymentService, paymentProvider)
      _ = paymentLinker.linkToInvoices(invoiceIdWithAuditId)
    } yield ???
}
