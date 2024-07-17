package com.jcube.quickbooks.services

import cats.effect.kernel.Async
import cats.implicits.{toFlatMapOps, toFunctorOps, toTraverseOps}
import cats.syntax.either._
import com.jcube.quickbooks.mappers.AuditToInvoiceMapper
import com.jcube.quickbooks.model.audit.{AuditRecord, AuditRecords}
import com.jcube.quickbooks.model.online.Invoice
import io.circe.parser._

import scala.io.Source

trait InvoiceETL[F[_]] {

  protected def extract(): F[AuditRecords]

  protected def transform(auditRecords: AuditRecords): F[List[Invoice]]

  protected def load(invoices: List[Invoice]): F[Unit]

  def run(): F[Unit]
}

object InvoiceETL {
  def apply[F[_] : Async](itemService: ItemService[F],
                          accountService: AccountService[F],
                          invoiceService: InvoiceService[F]): InvoiceETL[F] = new InvoiceETL[F] {

    //todo should be best effort, so recover from failures
    private val toInvoiceFn: AuditRecord => F[Invoice] = new AuditToInvoiceMapper[F](accountService, itemService).map(_)

    override protected def extract(): F[AuditRecords] = {
      //val source = Source.fromFile("audit.json")
      val source = Source.fromFile("audit_log_38469.json")
      val jsonStr = source.getLines().mkString("\n")
      source.close()
      decode[AuditRecords](jsonStr).liftTo
    }

    override protected def transform(auditRecords: AuditRecords): F[List[Invoice]] =
      auditRecords.logs.traverse {
        toInvoiceFn
      }

    //todo should be best effort, so recover from failures
    override protected def load(invoices: List[Invoice]): F[Unit] =
      invoices.traverse(invoiceService.create).map(_.void)

    override def run(): F[Unit] =
      for {
        auditRecords <- extract()
        invoices <- transform(auditRecords)
        _ <- load(invoices)
      } yield ()
  }
}
