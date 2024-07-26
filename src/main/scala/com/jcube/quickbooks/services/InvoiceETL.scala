package com.jcube.quickbooks.services

import cats.effect.kernel.Async
import cats.implicits.{toFlatMapOps, toFunctorOps, toTraverseOps}
import cats.syntax.either._
import com.jcube.quickbooks.mappers.{AuditToInvoiceMapper, AuditToPaymentLineMapper}
import com.jcube.quickbooks.model.audit.{AuditRecord, AuditRecords, Entity}
import com.jcube.quickbooks.model.online.{Invoice, InvoiceAndPayment, SlimPayment}
import io.circe.parser._
import io.circe.syntax.EncoderOps

import scala.io.Source

/*
Production servers
500 requests per minute, per realm ID.
10 concurrent requests per realm ID and app.
Recommended maximum number of payloads in a single batch request is 30.
Throttled at 40 requests per minute, per realm ID.

https://developer.intuit.com/app/developer/qbo/docs/learn/rest-api-features
 */
trait InvoiceETL[F[_]] {

  protected def extract(): F[AuditRecords]

  protected def transform(auditRecords: AuditRecords): F[List[InvoiceAndPayment]]

  protected def load(invoices: List[InvoiceAndPayment]): F[Unit]

  def run(): F[Unit]
}

object InvoiceETL {
  def apply[F[_] : Async](itemService: ItemService[F],
                          accountService: AccountService[F],
                          invoiceService: InvoiceService[F],
                          paymentService: PaymentService[F]): InvoiceETL[F] = new InvoiceETL[F] {

    //todo should be best effort, so recover from failures
    private val toInvoiceFn: AuditRecord => F[Invoice] = new AuditToInvoiceMapper[F](accountService, itemService).map(_)

    private def toPaymentLineFn(entity: Entity): Invoice.InvoiceId => List[SlimPayment] = new AuditToPaymentLineMapper().map(entity, _)

    //todo we need to only take the first for each "what.id"
    override protected def extract(): F[AuditRecords] = {
      //val source = Source.fromFile("audit.json")
      //val source = Source.fromFile("audit_log_38469.json")
      val source = Source.fromFile("audit_log_38672_complex.json")
      val jsonStr = source.getLines().mkString("\n")
      source.close()
      decode[AuditRecords](jsonStr).liftTo
    }

    override protected def transform(auditRecords: AuditRecords): F[List[InvoiceAndPayment]] =
      auditRecords.logs.traverse { auditRecord =>
        toInvoiceFn(auditRecord).map(invoice => InvoiceAndPayment(invoice, toPaymentLineFn(auditRecord.what.entity)))
      }

    //todo should be best effort, so recover from failures
    override protected def load(invoices: List[InvoiceAndPayment]): F[Unit] =
      invoices.traverse { case InvoiceAndPayment(invoice, createPayment) =>
        invoiceService.create(invoice).flatMap { invoiceId =>
          val pmt = createPayment(invoiceId)
          paymentService.update(pmt)
        }
      }.map(_.void)

    override def run(): F[Unit] =
      for {
        auditRecords <- extract()
        invoices <- transform(auditRecords)
        _ <- load(invoices)
      } yield ()
  }
}
