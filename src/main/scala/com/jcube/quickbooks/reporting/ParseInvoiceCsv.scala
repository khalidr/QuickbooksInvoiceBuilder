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
  case class InvoiceReportLine(customer: CustomerRef, auditId: AuditId, docNumber: DocNumber, invoiceId: Option[InvoiceId], success: Boolean, errorMsg: Option[String])

  def apply[F[_] : MonadThrow](path: Path): F[List[InvoiceReportLine]] = {

    def reportLines = Using.resource(Source.fromFile(path.toFile)) { source =>
      source.getLines().toList.traverse { line =>
        val Array(customerUrlStr, auditUrlStr, docNumberStr, maybeInvoice, success, maybeError, _) = line.split(",")

        for {
          customerUrl <- Uri.parse(customerUrlStr).leftMap(CsvParseError)
          customerId = CustomerRef.forId(customerUrl.pathSegments.toString)
          auditUrl <- Uri.parse(auditUrlStr).leftMap(CsvParseError)
          auditId = AuditId(auditUrl.pathSegments.toString)
          docNumber = DocNumber(docNumberStr)
          invoiceId = if (maybeInvoice.isBlank) None else Some(InvoiceId(maybeInvoice))
          errorStr = if (maybeError.isBlank) None else maybeError.some

        } yield InvoiceReportLine(customerId, auditId, docNumber, invoiceId, success.toBoolean, errorStr)

      }
    }

    Either.catchNonFatal(reportLines).flatten.liftTo
  }
}
