package com.jcube.quickbooks

import cats.effect.{IO, IOApp}
import cats.syntax.either._
import com.jcube.quickbooks.model.Config
import com.jcube.quickbooks.services.{AccountService, AuditRecordService, InvoiceETL, InvoiceService, ItemService, PaymentService, UnappliedPaymentsProvider}
import io.circe.generic.auto._

import java.nio.file.Paths


object Main extends IOApp.Simple {

  override def run: IO[Unit] =
    for {
      config <- Config.load().liftTo[IO]
      accountSvc = AccountService[IO](config)
      itemSvc = ItemService[IO](config)
      paymentSvc = PaymentService[IO](config)
      invoiceSvc = InvoiceService[IO](config)
      auditService = AuditRecordService[IO](config)
      unappliedPaymentProvider = UnappliedPaymentsProvider(paymentSvc)
      _ <- InvoiceETL.forDateRange(config, itemSvc, accountSvc, invoiceSvc, paymentSvc, auditService, unappliedPaymentProvider).run()
    } yield ()

}

object FromFileMain extends IOApp.Simple {

  override def run: IO[Unit] =
    for {
      config <- Config.load().liftTo[IO]
      accountSvc = AccountService[IO](config)
      itemSvc = ItemService[IO](config)
      paymentSvc = PaymentService[IO](config)
      invoiceSvc = InvoiceService[IO](config)
      auditService = AuditRecordService[IO](config)
      unappliedPaymentProvider = UnappliedPaymentsProvider(paymentSvc)
      _ <- InvoiceETL.forDeletedInvoicesFromFile(
        Paths.get("deleted_auditRecords_2000-05-03T04.00.00Z-2024-05-05T03.59.59Z.json"),
        config,
        itemSvc,
        accountSvc,
        invoiceSvc,
        paymentSvc,
        auditService,
        unappliedPaymentProvider).run()
    } yield ()
}
