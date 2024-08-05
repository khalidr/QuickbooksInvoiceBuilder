package com.jcube.quickbooks

import cats.effect.{IO, IOApp}
import cats.syntax.either._
import com.jcube.quickbooks.model.Config
import com.jcube.quickbooks.services.{AccountService, AuditRecordService, InvoiceETL, InvoiceService, ItemService, PaymentService}
import io.circe.generic.auto._


object Main extends IOApp.Simple {

  override def run: IO[Unit] =
    for {
      config <- Config.load().liftTo[IO]
      accountSvc = AccountService[IO](config)
      itemSvc = ItemService[IO](config)
      paymentSvc = PaymentService[IO](config)
      invoiceSvc = InvoiceService[IO](config)
      auditService = AuditRecordService[IO](config)
      _ <- InvoiceETL.forDateRange(config, itemSvc, accountSvc, invoiceSvc, paymentSvc, auditService).run()
    } yield ()

}
