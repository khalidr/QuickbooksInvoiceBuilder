package com.jcube.quickbooks.reporting

import cats.effect.kernel.Async
import com.jcube.quickbooks.model.audit.Transaction.CustomerId
import com.jcube.quickbooks.model.audit.What.AuditId
import com.jcube.quickbooks.model.online.Invoice.InvoiceId
import com.jcube.quickbooks.model.online.Payment.PaymentId
import com.jcube.quickbooks.reporting.PaymentLinkerCsvLogger.{CsvFilePath, Header}
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger

import java.nio.file.{Path, Paths}
import java.time.LocalDateTime
import java.time.format.DateTimeFormatter

class PaymentLinkerCsvLogger[F[_] : Async](logger: Logger[F]) extends CsvLogger {

  writeHeader(CsvFilePath, Header)

  private def now = LocalDateTime.now().format(DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm:ss.SSS"))

  def log(customerId: Option[CustomerId], invoiceId: InvoiceId, auditId: AuditId, paymentIds: List[PaymentId]): F[Unit] =
    logger.debug(s"${customerId.map(_.value).getOrElse("")},${auditId.value},${invoiceId.value},${paymentIds.map(_.value).mkString(";")},true,,$now")

  def logFailure(auditId: AuditId, invoiceId: InvoiceId, error: Throwable): F[Unit] =
    logger.debug(s",${auditId.value},${invoiceId.value},,false,${reformatError(error.getMessage)},$now")
}

object PaymentLinkerCsvLogger {
  def apply[F[_] : Async](): PaymentLinkerCsvLogger[F] = {
    val logger = Slf4jLogger.getLogger[F]
    new PaymentLinkerCsvLogger[F](logger)
  }

  val Header = "CustomerId,AuditId,InvoiceId,PaymentIds,success,errorMsg,timestamp\n"
  val CsvFilePath: Path = Paths.get("logs/payments.csv")
}
