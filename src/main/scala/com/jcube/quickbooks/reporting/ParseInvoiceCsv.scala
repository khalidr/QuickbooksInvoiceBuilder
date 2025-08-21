package com.jcube.quickbooks.reporting

import cats.MonadThrow
import cats.implicits.{catsSyntaxOptionId, toTraverseOps}
import cats.syntax.either._
import com.jcube.quickbooks.model.CsvParseError
import com.jcube.quickbooks.model.audit.What.AuditId
import com.jcube.quickbooks.model.online.CustomerRef
import com.jcube.quickbooks.model.online.Invoice.{DocNumber, InvoiceId}
import sttp.model.Uri

import java.nio.file.Path
import scala.io.Source
import scala.util.Using


object ParseInvoiceCsv {
  case class InvoiceReportLine(customer: CustomerRef, auditId: AuditId, docNumber: DocNumber, invoiceId: Option[InvoiceId], success: Boolean, retry: Boolean, errorMsg: Option[String])

  def apply[F[_] : MonadThrow](path: Path): F[List[InvoiceReportLine]] = {

    def getParam(param: String, url: Uri): Either[CsvParseError, String] =
      Either.fromOption(url.paramsMap.get(param), CsvParseError(s"param $param not found in url $url"))

    def reportLines = Using.resource(Source.fromFile(path.toFile)) { source =>
      source.getLines().drop(1).toList.filterNot(l => l.isBlank || l.isEmpty).traverse { line =>
        val Array(customerUrlStr, auditUrlStr, docNumberStr, maybeInvoice, success, maybeRetryStr, maybeError, _) = line.split(",")

        for {
          customerIdStr <-
            Uri.parse(customerUrlStr)
              .leftMap(CsvParseError)
              .flatMap(getParam("nameId", _))
          customerId = CustomerRef.forId(customerIdStr)
          auditIdStr <-
            Uri.parse(auditUrlStr)
              .leftMap(CsvParseError)
              .flatMap(getParam("txnId", _))

          auditId = AuditId(auditIdStr)
          docNumber = DocNumber(docNumberStr)
          invoiceId <- if (maybeInvoice.isBlank) None.asRight else Uri.parse(maybeInvoice).leftMap(CsvParseError).map(uri => InvoiceId(uri.paramsMap("txnId")).some)
          errorStr = if (maybeError.isBlank) None else maybeError.some
          retry = if (maybeRetryStr.isBlank || maybeRetryStr.isEmpty || maybeRetryStr == """""""") false else maybeRetryStr.toBoolean
        } yield InvoiceReportLine(customerId, auditId, docNumber, invoiceId, success.toBoolean, retry, errorStr)

      }
    }

    Either.catchNonFatal(reportLines).flatten.liftTo
  }
}
