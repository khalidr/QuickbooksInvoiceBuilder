package com.jcube.quickbooks.reporting

import cats.effect.kernel.Async
import cats.implicits.catsSyntaxOptionId
import com.jcube.quickbooks.RemoveInvalidInvoices.Invoices
import com.jcube.quickbooks.model.online.Invoice
import com.jcube.quickbooks.model.online.Invoice.DocNumber
import com.jcube.quickbooks.model.online.TxnType.Payment
import org.typelevel.log4cats.slf4j.Slf4jLogger

import java.nio.file.Path

class DeleteInvoicesCsvLogger[F[_]](logger: org.typelevel.log4cats.Logger[F]) extends CsvLogger {

  import DeleteInvoicesCsvLogger._

  writeHeader(CsvFilePath, Header)

  def log(invoices: Invoices, dryRun: Boolean): F[Unit] =
    logLine(
      CsvLine(
        docNumberToDelete = invoices.toDelete.DocNumber,
        maybeDeletedInvoice = invoices.toDelete.some,
        maybeRestoredInvoice = invoices.restored.some,
        dryRun = dryRun,
        error = None,
        success = true
      )
    )

  def logFailure(invoiceToDelete: Invoice, restoredInvoice: Invoice, dryRun: Boolean, error: Throwable): F[Unit] =
    logLine(
      CsvLine(
        docNumberToDelete = invoiceToDelete.DocNumber,
        maybeDeletedInvoice = invoiceToDelete.some,
        maybeRestoredInvoice = restoredInvoice.some,
        dryRun = dryRun,
        error = Some(error.getMessage),
        success = false
      )
    )

  def logFailure(restoredDocNum: DocNumber, dryRun: Boolean, error: Throwable): F[Unit] =
    logLine(
      CsvLine(
        docNumberToDelete = restoredDocNum.withoutMarker,
        maybeDeletedInvoice = None,
        maybeRestoredInvoice = None,
        dryRun = dryRun,
        error = Some(error.getMessage),
        success = false
      )
    )

  def logFailure(invoices: Invoices, dryRun: Boolean, error: Throwable): F[Unit] =
    logLine(
      CsvLine(
        docNumberToDelete = invoices.toDelete.DocNumber,
        maybeDeletedInvoice = invoices.toDelete.some,
        maybeRestoredInvoice = invoices.restored.some,
        dryRun = dryRun,
        error = Some(error.getMessage),
        success = false
      )
    )

  private def logLine(line: CsvLine): F[Unit] = {
    logger.debug(
      s"${
        s"${line.maybeDeletedInvoice.map(_.customerUrl).getOrElse("")}," +
          s"${line.docNumberToDelete.withMarker.value}," +
          s"${line.docNumberToDelete.value}," +
          s"${line.maybeRestoredInvoice.flatMap(_.invoiceUrl).getOrElse("")}," +
          s"${line.maybeDeletedInvoice.flatMap(_.invoiceUrl).getOrElse("")}," +
          s"${line.maybeDeletedInvoice.flatMap(_.auditUrl).getOrElse("")}," +
          s"${line.maybeDeletedInvoice.map(_.LinkedTxn.filter(_.TxnType == Payment).map(link => s"$PaymentUrlPrefix=${link.TxnId}").mkString(";")).getOrElse("")}," +
          s"${line.dryRun}," +
          s"${line.success}," +
          s"${line.error.map(reformatError).getOrElse("")}," +
          s"${java.time.Instant.now.toString}"
      }"
    )
  }
}

object DeleteInvoicesCsvLogger {

  def apply[F[_] : Async](): DeleteInvoicesCsvLogger[F] = {
    val logger = Slf4jLogger.getLogger[F]
    new DeleteInvoicesCsvLogger[F](logger)
  }

  val CsvFilePath: Path = Path.of("logs/delete_invoices.csv")

  private case class CsvLine(
                              docNumberToDelete: DocNumber,
                              maybeDeletedInvoice: Option[Invoice],
                              maybeRestoredInvoice: Option[Invoice],
                              dryRun: Boolean,
                              error: Option[String],
                              success: Boolean
                            )


  val Header: String = "Customer,Restored DocNumber,DocNumber to Delete,Restored Invoice,Invoice to Delete,Audit Record of Invioce to Delete,Payments,DryRun,Successful,ErrMsg,Timestamp"
}
