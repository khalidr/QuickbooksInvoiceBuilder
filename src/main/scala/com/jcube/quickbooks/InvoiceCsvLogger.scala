package com.jcube.quickbooks

import cats.effect.kernel.Async
import com.jcube.quickbooks.model.audit.AuditRecord
import com.jcube.quickbooks.model.audit.Transaction.CustomerId
import com.jcube.quickbooks.model.audit.What.AuditId
import com.jcube.quickbooks.model.online.Invoice.{DocNumber, InvoiceId}
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger

import java.nio.file.{Files, Paths}
import java.time.LocalDateTime
import java.time.format.DateTimeFormatter
import scala.io.Source
import scala.util.Using

// csv logger
// customer, auditRecord, docNumber, invoice, success, errorMsg, timestamp
class InvoiceCsvLogger[F[_] : Async](logger: Logger[F]) {
  {
    val path = Paths.get("logs/invoices.csv")

    Using.resource(Source.fromFile(path.toFile)){f =>
      val firstLine = f.getLines().nextOption()
      val header = "customer,auditRecord,docNumber,invoice,success,errorMsg,timestamp\n"

      if(!firstLine.contains(header)) Files.write(path, header.getBytes)
    }
  }

  private val customerUrlPrefix = "https://qbo.intuit.com/app/customerdetail?nameId"
  private val auditUrlPrefix = "https://qbo.intuit.com/app/audithistory?txnId"
  private val invoiceUrlPrefix = "https://qbo.intuit.com/app/invoice?txnId"

  private def now = LocalDateTime.now().format(DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm:ss.SSS"))

  def log(customerId: CustomerId, auditId: AuditId, docNumber: DocNumber, invoiceId: InvoiceId): F[Unit] =
    logger.debug(s"$customerUrlPrefix=${customerId.value},$auditUrlPrefix=${auditId.value},${docNumber.value},$invoiceUrlPrefix=${invoiceId.value},true,,$now")


  def logFailure(id: AuditId, maybeCustomerId: Option[CustomerId], docNum: Option[String], error: String): F[Unit] = {
    logger.debug(s"${maybeCustomerId.map(cid => s"$customerUrlPrefix=${cid.value}").getOrElse("")},$auditUrlPrefix=${id.value},${docNum.getOrElse("")},,false,${error.replace("\n", " ")},$now")
  }

  private def logFailure(id: AuditId, maybeAuditRecord: Option[AuditRecord], msg: String): F[Unit] = {
    maybeAuditRecord match {
      case Some(auditRecord) =>
        val what = auditRecord.what
        logFailure(id, what.entity.TRANSACTION.map(_.contactId), what.entity.DOC_NUM, msg)
      case _ =>
        logger.debug(s",$auditUrlPrefix=${id.value},,,false,${msg.replace("\n", " ")},$now")
    }
  }

  def logFailure(id: AuditId, maybeAuditRecord: Option[AuditRecord], error: Throwable): F[Unit] =
    logFailure(id, maybeAuditRecord, error.getMessage)

  def logFailure(auditRecord: AuditRecord, error: Throwable): F[Unit] = logFailure(auditRecord.what.id, Some(auditRecord), error.getMessage)
}

object InvoiceCsvLogger {
  def create[F[_] : Async](): InvoiceCsvLogger[F] = {
    val logger = Slf4jLogger.getLogger
    new InvoiceCsvLogger(logger)
  }
}

