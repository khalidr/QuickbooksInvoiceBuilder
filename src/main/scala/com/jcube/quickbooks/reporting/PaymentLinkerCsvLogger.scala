package com.jcube.quickbooks.reporting

import cats.effect.kernel.Async
import com.jcube.quickbooks.model.audit.Transaction.CustomerId
import com.jcube.quickbooks.model.online.Invoice.{DocNumber, InvoiceId}
import com.jcube.quickbooks.model.online.{CustomerRef, Invoice, InvoiceAndPayments, Payment}
import com.jcube.quickbooks.reporting.PaymentLinkerCsvLogger.{CsvFilePath, Header}
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger

import java.nio.file.{Path, Paths}

class PaymentLinkerCsvLogger[F[_] : Async](logger: Logger[F]) extends CsvLogger {

  writeHeader(CsvFilePath, Header)

  def log(invoicesWithUnappliedPayments: InvoiceAndPayments): F[Unit] = {
    val InvoiceAndPayments(invoice, payments) = invoicesWithUnappliedPayments
    val paymentAmounts = payments.map(_.UnappliedAmt.getOrElse(0.0))
    val customerId = invoice.CustomerRef.value
    logger.debug(s"${s"$CustomerUrlPrefix=$customerId"},${invoice.DocNumber.value},${invoice.Id.map(id => s"$InvoiceUrlPrefix=$id").getOrElse("")}," +
      s"${payments.map(payment => s"$PaymentUrlPrefix=${payment.Id.value}").mkString(" ")},${paymentAmounts.mkString(";")},${invoice.Balance.getOrElse("")},${paymentAmounts.sum},${invoicesWithUnappliedPayments.balancePaidInFull},true,,$now")
  }

/*
  def logFailure(auditId: AuditId, invoice: Option[Invoice], error: Throwable): F[Unit] = {
    val invoiceUrl = invoice.flatMap(_.Id.map(id => s"$InvoiceUrlPrefix=${id.value}")).getOrElse("")
    logger.debug(s",$AuditUrlPrefix=${auditId.value},$invoiceUrl,,,${invoice.map(_.Balance).getOrElse("")},,false,${reformatError(error.getMessage)},$now")
  }
*/

  def logFailure(invoicesWithUnappliedPayments: InvoiceAndPayments, error: Throwable): F[Unit] = {
    val InvoiceAndPayments(invoice, payments) = invoicesWithUnappliedPayments
    val customerId = invoice.CustomerRef.value
    val paymentAmounts = payments.map(_.UnappliedAmt.getOrElse(0.0))
    logger.debug(s"${s"$CustomerUrlPrefix=$customerId"},${invoice.DocNumber.value},${invoice.Id.getOrElse("")}," +
      s"${payments.map(payment => s"$PaymentUrlPrefix=${payment.Id.value}").mkString(" ")},${paymentAmounts.mkString(";")},${invoice.Balance.getOrElse("")},${paymentAmounts.sum},${invoicesWithUnappliedPayments.balancePaidInFull},false,${reformatError(error.getMessage)},$now")
  }

  def logFailure(invoice: Invoice, payment: Payment, error: Throwable): F[Unit] = {
    logFailure(InvoiceAndPayments(invoice = invoice, payments = List(payment)), error)
  }

  def logFailure(customer: CustomerRef, docNumber: DocNumber, error: Throwable): F[Unit] =
    logger.debug(s"$CustomerUrlPrefix=${customer.value},${docNumber.value},,,,,,false,false,${reformatError(error.getMessage)},$now")
}

object PaymentLinkerCsvLogger {
  def apply[F[_] : Async](): PaymentLinkerCsvLogger[F] = {
    val logger = Slf4jLogger.getLogger[F]
    new PaymentLinkerCsvLogger[F](logger)
  }

  val Header = "CustomerId,DocNumber,Invoice,Payments,Payment Amounts,Invoice Balance,Payments total,balance Paid in Full,success,errorMsg,timestamp"
  val CsvFilePath: Path = Paths.get("logs/payments.csv")
}
