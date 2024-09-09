package com.jcube.quickbooks

import cats.effect.kernel.Async
import cats.implicits.{catsSyntaxApplicativeId, catsSyntaxFlatMapOps}
import com.jcube.quickbooks.model.audit.Transaction.CustomerId
import com.jcube.quickbooks.model.audit.What.AuditId
import com.jcube.quickbooks.model.online.Invoice.InvoiceId
import com.jcube.quickbooks.model.online.Payment.PaymentId
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger

import java.nio.file.{Files, Paths}
import java.time.LocalDateTime
import java.time.format.DateTimeFormatter
import scala.io.Source
import scala.util.Using

class PaymentLinkerCsvLogger[F[_] : Async](logger: Logger[F]) {
  {
    val path = Paths.get("logs/payments.csv")

    Using.resource(Source.fromFile(path.toFile)) { f =>
      val firstLine = f.getLines().nextOption()
      val header = "CustomerId,AuditId,InvoiceId,PaymentIds,success,errorMsg,timestamp\n"
      if (!firstLine.contains(header)) Files.write(path, header.getBytes)
    }
  }

  private def now = LocalDateTime.now().format(DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm:ss.SSS"))

  def log(customerId: Option[CustomerId], invoiceId: InvoiceId, auditId: AuditId, paymentIds: List[PaymentId]): F[Unit] =
    logger.debug(s"${customerId.map(_.value).getOrElse("")},${auditId.value},${invoiceId.value},${paymentIds.map(_.value).mkString(";")},true,,$now")

  def logFailure(auditId: AuditId, invoiceId: InvoiceId, error: Throwable): F[Unit] =
    logger.debug(s",${auditId.value},${invoiceId.value},,false,${error.getMessage.replace("\n", " ")},$now")
}

object PaymentLinkerCsvLogger {
  def apply[F[_] : Async](): PaymentLinkerCsvLogger[F] = {
    val logger = Slf4jLogger.getLogger[F]
    new PaymentLinkerCsvLogger[F](logger)
  }
}
