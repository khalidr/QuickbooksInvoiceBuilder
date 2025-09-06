package com.jcube.quickbooks.reporting

import cats.effect.kernel.Async
import cats.implicits.catsSyntaxOptionId
import com.jcube.quickbooks.model.online.Invoice
import com.jcube.quickbooks.model.online.Invoice.DocNumber
import org.typelevel.log4cats.slf4j.Slf4jLogger

import java.nio.file.Path

class CompareInvoicesCsvLogger[F[_]](logger: org.typelevel.log4cats.Logger[F]) extends CsvLogger {
  import CompareInvoicesCsvLogger._

  writeHeader(CsvFilePath, Header)

  def log(restored: Invoice, existing: Invoice): F[Unit] =
    logLine(
      CsvLine(
        docNumber = restored.DocNumber,
        restored = restored.some,
        existing = existing.some,
        error = None
      )
    )

  def logFailure(restored: Invoice, existing: Invoice, error: Throwable): F[Unit] =
    logLine(
      CsvLine(
        docNumber = restored.DocNumber,
        restored = restored.some,
        existing = existing.some,
        error = Some(error.getMessage)
      )
    )

  def logFailure(docNumber: DocNumber, error: Throwable): F[Unit] =
    logLine(
      CsvLine(
        docNumber = docNumber,
        restored = None,
        existing = None,
        error = Some(error.getMessage)
      )
    )

  private def logLine(line: CsvLine): F[Unit] = {
    val csvLine =
      s"${line.docNumber}," +
        s"${line.restored.flatMap(_.invoiceUrl).getOrElse("")}," +
        s"${line.existing.flatMap(_.invoiceUrl).getOrElse("")}," +
        s"${line.restored.flatMap(_.Balance).getOrElse(0)}," +
        s"${line.existing.flatMap(_.Balance).getOrElse(0)}," +
        s"${reformatError(line.error.getOrElse(""))}," +
        s"$now"

    logger.debug(csvLine)
  }
}

object CompareInvoicesCsvLogger {
  val CsvFilePath: Path = Path.of("logs/compare_invoices.csv")
  val Header = "restored Doc Number,restored invoice,existing invoice,restored balance,existing balance,error,timestamp"

  private case class CsvLine(
                              docNumber: DocNumber,
                              restored: Option[Invoice],
                              existing: Option[Invoice],
                              error: Option[String]
                            )

  def apply[F[_] : Async](): CompareInvoicesCsvLogger[F] = {
    val logger = Slf4jLogger.getLogger[F]
    new CompareInvoicesCsvLogger[F](logger)
  }
}
