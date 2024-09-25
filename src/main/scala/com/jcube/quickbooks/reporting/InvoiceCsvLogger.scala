package com.jcube.quickbooks.reporting

import cats.effect.kernel.Async
import cats.syntax.applicative._
import com.jcube.quickbooks.model.audit.AuditRecord
import com.jcube.quickbooks.model.audit.Transaction.CustomerId
import com.jcube.quickbooks.model.audit.What.AuditId
import com.jcube.quickbooks.model.online.Invoice.{DocNumber, InvoiceId}
import com.jcube.quickbooks.reporting.InvoiceCsvLogger.{AuditUrlPrefix, CsvFilePath, CustomerUrlPrefix, Headers, InvoiceUrlPrefix}
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger

import java.nio.file.{Path, Paths}

trait InvoiceCsvLogger[F[_]] {
  def log(customerId: CustomerId, auditId: AuditId, docNumber: DocNumber, invoiceId: InvoiceId): F[Unit]

  def logFailure(id: AuditId, maybeCustomerId: Option[CustomerId], docNum: Option[String], error: String): F[Unit]

  def logFailure(id: AuditId, maybeAuditRecord: Option[AuditRecord], error: Throwable): F[Unit]

  def logFailure(auditRecord: AuditRecord, error: Throwable): F[Unit]
}

// csv logger
// customer, auditRecord, docNumber, invoice, success, retry, errorMsg, timestamp
class DefaultInvoiceCsvLogger[F[_] : Async] (logger: Logger[F]) extends InvoiceCsvLogger[F] with CsvLogger{

  writeHeader(CsvFilePath, Headers)

  def log(customerId: CustomerId, auditId: AuditId, docNumber: DocNumber, invoiceId: InvoiceId): F[Unit] =
    logger.debug(s"$CustomerUrlPrefix=${customerId.value},$AuditUrlPrefix=${auditId.value},${docNumber.value},$InvoiceUrlPrefix=${invoiceId.value},true,,,$now")


  def logFailure(id: AuditId, maybeCustomerId: Option[CustomerId], docNum: Option[String], error: String): F[Unit] = {
    logger.debug(s"${maybeCustomerId.map(cid => s"$CustomerUrlPrefix=${cid.value}").getOrElse("")},$AuditUrlPrefix=${id.value},${docNum.getOrElse("")},,false,,${reformatError(error)},$now")
  }

  private def logFailure(id: AuditId, maybeAuditRecord: Option[AuditRecord], msg: String): F[Unit] = {
    maybeAuditRecord match {
      case Some(auditRecord) =>
        val what = auditRecord.what
        logFailure(id, what.entity.TRANSACTION.map(_.contactId), what.entity.DOC_NUM, msg)
      case _ =>
        logger.debug(s",$AuditUrlPrefix=${id.value},,,false,,${reformatError(msg)},$now")
    }
  }

  def logFailure(id: AuditId, maybeAuditRecord: Option[AuditRecord], error: Throwable): F[Unit] =
    logFailure(id, maybeAuditRecord, error.getMessage)

  def logFailure(auditRecord: AuditRecord, error: Throwable): F[Unit] = logFailure(auditRecord.what.id, Some(auditRecord), error.getMessage)
}

class NoopInvoiceLogger[F[_]: Async] extends InvoiceCsvLogger[F] {
  override def log(customerId: CustomerId, auditId: AuditId, docNumber: DocNumber, invoiceId: InvoiceId): F[Unit] = ().pure

  override def logFailure(id: AuditId, maybeCustomerId: Option[CustomerId], docNum: Option[String], error: String): F[Unit] = ().pure

  override def logFailure(id: AuditId, maybeAuditRecord: Option[AuditRecord], error: Throwable): F[Unit] = ().pure

  override def logFailure(auditRecord: AuditRecord, error: Throwable): F[Unit] = ().pure
}

object InvoiceCsvLogger {
  def create[F[_] : Async](): InvoiceCsvLogger[F] = {
    val logger = Slf4jLogger.getLogger
    new DefaultInvoiceCsvLogger(logger)
  }

  val CustomerUrlPrefix = "https://qbo.intuit.com/app/customerdetail?nameId"
  val AuditUrlPrefix = "https://qbo.intuit.com/app/audithistory?txnId"
  val InvoiceUrlPrefix = "https://qbo.intuit.com/app/invoice?txnId"
  val Headers = "customer,auditRecord,docNumber,invoice,success,retry,errorMsg,timestamp"
  val CsvFilePath: Path = Paths.get("logs/invoices.csv")
}

