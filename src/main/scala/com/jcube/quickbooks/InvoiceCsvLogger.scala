package com.jcube.quickbooks

import cats.effect.kernel.Async
import com.jcube.quickbooks.model.audit.AuditRecord
import com.jcube.quickbooks.model.audit.Transaction.CustomerId
import com.jcube.quickbooks.model.audit.What.AuditId
import com.jcube.quickbooks.model.online.Invoice.{DocNumber, InvoiceId}
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger

import java.time.LocalDateTime

// csv logger
// customerId, auditId, docNumber, invoiceId, success, errorMsg
class InvoiceCsvLogger[F[_] : Async](logger: Logger[F]) {

  private def now = LocalDateTime.now()

  def log(customerId: CustomerId, auditId: AuditId, docNumber: DocNumber, invoiceId: InvoiceId): F[Unit] =
  logger.debug(s"${customerId.value},${auditId.value},${docNumber.value},${invoiceId.value},true,,$now")


  def logFailure(id: AuditId, customerId: Option[CustomerId], docNum: Option[String], error: String): F[Unit] = {
    logger.debug(s"${customerId.map(_.value).getOrElse("")},${id.value},${docNum.getOrElse("")},,false,${error.replace("\n", " ")},$now")
  }

  def logFailure(id: AuditId, maybeAuditRecord: Option[AuditRecord], msg: String): F[Unit] = {
    maybeAuditRecord match {
      case Some(auditRecord) =>
        val what = auditRecord.what
        logFailure(id, what.entity.TRANSACTION.map(_.contactId), what.entity.DOC_NUM, msg)
      case _ =>
        logger.debug(s",${id.value},,,false,${msg.replace("\n", " ")},$now")
    }
  }

  def logFailure(auditRecord: AuditRecord, error: Throwable): F[Unit] = logFailure(auditRecord.what.id, Some(auditRecord), error.getMessage)
}

object InvoiceCsvLogger {
  def create[F[_] : Async](): InvoiceCsvLogger[F] =
    {
      val logger = Slf4jLogger.getLogger
      new InvoiceCsvLogger(logger)
    }
}

