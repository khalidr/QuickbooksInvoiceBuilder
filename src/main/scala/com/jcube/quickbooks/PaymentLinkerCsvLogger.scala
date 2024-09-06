package com.jcube.quickbooks

import cats.effect.kernel.Async
import cats.implicits.{catsSyntaxApplicativeId, catsSyntaxFlatMapOps}
import com.jcube.quickbooks.model.audit.Transaction.CustomerId
import com.jcube.quickbooks.model.audit.What.AuditId
import com.jcube.quickbooks.model.online.Invoice.InvoiceId
import com.jcube.quickbooks.model.online.Payment.PaymentId
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger

class PaymentLinkerCsvLogger[F[_] : Async](logger: Logger[F]) {
  //logger.debug("customerId,auditId,docNumber,invoiceId,success,errorMsg")
  logger.info("CustomerId,AuditId,InvoiceId,PaymentIds,successful,FailureMessage") >> ().pure

  def log(customerId: Option[CustomerId], invoiceId: InvoiceId, auditId: AuditId, paymentIds: List[PaymentId]): F[Unit] =
    logger.debug(s"${customerId.map(_.value).getOrElse("")},${invoiceId.value},${auditId.value},${paymentIds.map(_.value).mkString(";")},true,")

  def logFailure(auditId: AuditId, invoiceId: InvoiceId, error: Throwable): F[Unit] =
    logger.debug(s",${auditId.value},${invoiceId.value},,false,${error.getMessage.replace("\n", " ")}")
}

object PaymentLinkerCsvLogger {
  def apply[F[_] : Async](): PaymentLinkerCsvLogger[F] = {
    val logger = Slf4jLogger.getLogger[F]
    new PaymentLinkerCsvLogger[F](logger)
  }
}
