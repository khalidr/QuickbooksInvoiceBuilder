package com.jcube.quickbooks.reporting

import cats.effect.kernel.Async
import com.jcube.quickbooks.model.online.Invoice.DocNumber
import com.jcube.quickbooks.model.online.{CustomerRef, Invoice, InvoiceAndPayments, InvoiceWithLinkedPayments, Payment}
import com.jcube.quickbooks.reporting.PaymentLinkerCsvLogger.{CsvFilePath, Header}
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger

import java.nio.file.{Path, Paths}

class PaymentLinkerCsvLogger[F[_] : Async](logger: Logger[F]) extends CsvLogger {

  writeHeader(CsvFilePath, Header)

  def log(invoicesWithUnappliedPayments: InvoiceAndPayments, dryRun: Boolean): F[Unit] = {
    val InvoiceAndPayments(invoice, payments) = invoicesWithUnappliedPayments
    val paymentAmounts = payments.map(_.UnappliedAmt.getOrElse(0.0))
    val customerId = invoice.CustomerRef.value
    val line = s"${s"$CustomerUrlPrefix=$customerId"},${invoice.DocNumber.value},${invoice.Id.map(id => s"$InvoiceUrlPrefix=$id").getOrElse("")}," +
      s"${payments.map(toPaymentUrl).mkString(" ")},${paymentAmounts.mkString(";")},${invoice.Balance.getOrElse("")},${paymentAmounts.sum}," +
      s"${invoicesWithUnappliedPayments.balancePaidInFull},true,$dryRun,,$now,${payments.flatMap(_.TxnDate).mkString(";")}," +
      s"${payments.flatMap(_.TxnDate).minOption.getOrElse("")},${payments.flatMap(_.TxnDate).maxOption.getOrElse("")},${filterPaymentsSixMonthsAfterInvoiceDate(invoice, payments)}"

    logger.debug(line)
  }

  def logFailure(invoicesWithUnappliedPayments: InvoiceAndPayments, dryRun: Boolean, error: Throwable): F[Unit] = {
    val InvoiceAndPayments(invoice, payments) = invoicesWithUnappliedPayments
    val customerId = invoice.CustomerRef.value
    val paymentAmounts = payments.map(_.UnappliedAmt.getOrElse(0.0))
    val paymentsMadSixMonthsAfterInvoiceDate = filterPaymentsSixMonthsAfterInvoiceDate(invoice, payments)
    logger.debug(s"${s"$CustomerUrlPrefix=$customerId"},${invoice.DocNumber.value},${invoice.Id.getOrElse("")}," +
      s"${payments.map(toPaymentUrl).mkString(" ")},${paymentAmounts.mkString(";")},${invoice.Balance.getOrElse("")},${paymentAmounts.sum},${invoicesWithUnappliedPayments.balancePaidInFull}," +
      s"false,$dryRun,${reformatError(error.getMessage)},$now,${payments.flatMap(_.TxnDate).mkString(";")},${payments.flatMap(_.TxnDate).minOption.getOrElse("")}," +
      s"${payments.flatMap(_.TxnDate).maxOption.getOrElse("")},$paymentsMadSixMonthsAfterInvoiceDate")
  }

  private def filterPaymentsSixMonthsAfterInvoiceDate(invoice: Invoice, payments: List[Payment]) = {
    {
      for {
        payment <- payments
        txnDate <- payment.TxnDate
        if txnDate.isAfter(invoice.TxnDate.getOrElse(txnDate).plusMonths(6))
      } yield {
        s"$PaymentUrlPrefix=${payment.Id.value}"
      }
    }.mkString(";")
  }

  private def toPaymentUrl(payment: Payment) = {
    s"$PaymentUrlPrefix=${payment.Id.value}"
  }

  def logFailure(invoiceWithLinkedPayments: InvoiceWithLinkedPayments, dryRun: Boolean, error: Throwable): F[Unit] = {
    logFailure(InvoiceAndPayments(invoice = invoiceWithLinkedPayments.invoice, payments = invoiceWithLinkedPayments.linkedPayments), dryRun, error)
  }

  def logFailure(invoice: Invoice, payment: Payment, dryRun: Boolean, error: Throwable): F[Unit] = {
    logFailure(InvoiceAndPayments(invoice = invoice, payments = List(payment)), dryRun, error)
  }

  def logFailure(customer: CustomerRef, docNumber: DocNumber, dryRun: Boolean, error: Throwable): F[Unit] =
    logger.debug(s"$CustomerUrlPrefix=${customer.value},${docNumber.value},,,,,,false,false,$dryRun,${reformatError(error.getMessage)},$now,,,,")
}

object PaymentLinkerCsvLogger {
  def apply[F[_] : Async](): PaymentLinkerCsvLogger[F] = {
    val logger = Slf4jLogger.getLogger[F]
    new PaymentLinkerCsvLogger[F](logger)
  }

  val Header = "Customer,DocNumber,Invoice,Payments,Payment Amounts,Invoice Balance,Payments total,balance Paid in Full,success,dryRun,errorMsg,timestamp,Payment Dates,Min Payment Date,Max Payment Date,Payment 6+ months old"
  val CsvFilePath: Path = Paths.get("logs/payments.csv")
}
