package com.jcube.quickbooks.reporting

import cats.effect.kernel.Async
import com.jcube.quickbooks.model.audit.What.AuditId
import com.jcube.quickbooks.model.online.Invoice.DocNumber
import com.jcube.quickbooks.model.online.{CustomerRef, Invoice, InvoiceAndPayments, InvoiceWithLinkedPayments, InvoiceWithUnappliedAndAuditPayments, Payment}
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
    val line = s"${
      s"$CustomerUrlPrefix=$customerId"}," +
      s"${invoice.DocNumber.value}," +
      s"${invoice.Id.map(id => s"$InvoiceUrlPrefix=$id").getOrElse("")}," +
      s"," + // nothing for audit record link
      s"${payments.map(toPaymentUrl).mkString(" ")}," +
      s"," +// nothing for auditREcord payments
      s"${paymentAmounts.mkString(";")}," +
      s"${invoice.Balance.getOrElse("")}," +
      s"${paymentAmounts.sum}," +
      s","+
      s"${invoicesWithUnappliedPayments.balancePaidInFull}," +
      s"true," +
      s"$dryRun," +
      s"," +
      s"$now," +
      s"${payments.flatMap(_.TxnDate).mkString(";")}," +
      s"${payments.flatMap(_.TxnDate).minOption.getOrElse("")}," +
      s"${payments.flatMap(_.TxnDate).maxOption.getOrElse("")}," +
      s"${filterPaymentsSixMonthsAfterInvoiceDate(invoice, payments)}"

    logger.debug(line)
  }

  def log(invoiceWithUnappliedAndAuditPayments: InvoiceWithUnappliedAndAuditPayments, dryRun: Boolean): F[Unit] = {
    val InvoiceWithUnappliedAndAuditPayments(invoice, payments, auditPayments) = invoiceWithUnappliedAndAuditPayments
    val paymentAmounts = payments.map(_.UnappliedAmt.getOrElse(0.0))
    val customerId = invoice.CustomerRef.value
    val line = s"" +
      s"${s"$CustomerUrlPrefix=$customerId"}," +
      s"${invoice.DocNumber.value}," +
      s"${invoice.Id.map(id => s"$InvoiceUrlPrefix=$id").getOrElse("")}," +
      s"${auditPayments.headOption.map(record => s"$AuditUrlPrefix=${record.id.value}").getOrElse("")},"+
      s"${payments.map(toPaymentUrl).mkString(" ")}," +
      s"${auditPayments.map(payment => s"${payment.date} ${payment.amount}").mkString(";")},"+
      s"${paymentAmounts.mkString(";")}," +
      s"${invoice.Balance.getOrElse("")}," +
      s"${paymentAmounts.sum}," +
      s"${auditPayments.map(_.amount).sum},"+
      s"${invoiceWithUnappliedAndAuditPayments.balancePaidInFull}," +
      s"true," +
      s"$dryRun," +
      s"," +
      s"$now," +
      s"${payments.flatMap(_.TxnDate).mkString(";")}," +
      s"${payments.flatMap(_.TxnDate).minOption.getOrElse("")}," +
      s"${payments.flatMap(_.TxnDate).maxOption.getOrElse("")}," +
      s"${filterPaymentsSixMonthsAfterInvoiceDate(invoice, payments)}"

    logger.debug(line)
  }

  //"Customer,DocNumber,Invoice,AuditRecord,Payments,Balance Reductions In Audit Record,Payment Amounts,Invoice Balance,Payments total,Audit Record Payment Total,balance Paid in Full,success,dryRun,errorMsg,timestamp,Payment Dates,Min Payment Date,Max Payment Date,Payment 6+ months old"
  def logFailure(invoicesWithUnappliedPayments: InvoiceAndPayments, dryRun: Boolean, error: Throwable, auditId: Option[AuditId]): F[Unit] = {
    val InvoiceAndPayments(invoice, payments) = invoicesWithUnappliedPayments
    val customerId = invoice.CustomerRef.value
    val paymentAmounts = payments.map(_.UnappliedAmt.getOrElse(0.0))
    val paymentsMadSixMonthsAfterInvoiceDate = filterPaymentsSixMonthsAfterInvoiceDate(invoice, payments)
    logger.debug(s"${
      s"$CustomerUrlPrefix=$customerId"}," +
      s"${invoice.DocNumber.value}," +
      s"${invoice.Id.getOrElse("")}," +
      s"${auditId.map(id => s"$AuditUrlPrefix=${id.value}").getOrElse("")}," +
      s"${payments.map(toPaymentUrl).mkString(" ")}," +
      s","+
      s"${paymentAmounts.mkString(";")}," +
      s"${invoice.Balance.getOrElse("")}," +
      s"${paymentAmounts.sum}," +
      s","+
      s"${invoicesWithUnappliedPayments.balancePaidInFull}," +
      s"false," +
      s"$dryRun," +
      s"${reformatError(error.getMessage)}," +
      s"$now," +
      s"${payments.flatMap(_.TxnDate).mkString(";")}," +
      s"${payments.flatMap(_.TxnDate).minOption.getOrElse("")}," +
      s"${payments.flatMap(_.TxnDate).maxOption.getOrElse("")}," +
      s"$paymentsMadSixMonthsAfterInvoiceDate")
  }

  def logFailure(invoicesWithUnappliedPayments: InvoiceWithUnappliedAndAuditPayments, dryRun: Boolean, error: Throwable): F[Unit] = {
    val InvoiceWithUnappliedAndAuditPayments(invoice, payments, auditPayments) = invoicesWithUnappliedPayments
    val customerId = invoice.CustomerRef.value
    val paymentAmounts = payments.map(_.UnappliedAmt.getOrElse(0.0))
    val paymentsMadSixMonthsAfterInvoiceDate = filterPaymentsSixMonthsAfterInvoiceDate(invoice, payments)
    logger.debug(s"${
      s"$CustomerUrlPrefix=$customerId"}," +
      s"${invoice.DocNumber.value}," +
      s"${invoice.Id.getOrElse("")}," +
      s"${auditPayments.headOption.map(record => s"$AuditUrlPrefix=${record.id.value}").getOrElse("")}," +
      s"${payments.map(toPaymentUrl).mkString(" ")}," +
      s"${auditPayments.map(payment => s"${payment.date} ${payment.amount}").mkString(";")}," +
      s"${paymentAmounts.mkString(";")}," +
      s"${invoice.Balance.getOrElse("")}," +
      s"${paymentAmounts.sum}," +
      s"${auditPayments.map(_.amount).sum},"+
      s"${invoicesWithUnappliedPayments.balancePaidInFull}," +
      s"false," +
      s"$dryRun," +
      s"${reformatError(error.getMessage)}," +
      s"$now," +
      s"${payments.flatMap(_.TxnDate).mkString(";")}," +
      s"${payments.flatMap(_.TxnDate).minOption.getOrElse("")}," +
      s"${payments.flatMap(_.TxnDate).maxOption.getOrElse("")}," +
      s"$paymentsMadSixMonthsAfterInvoiceDate")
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
    logFailure(InvoiceAndPayments(invoice = invoiceWithLinkedPayments.invoice, payments = invoiceWithLinkedPayments.linkedPayments), dryRun, error, None)
  }

  def logFailure(invoiceWithLinkedPayments: InvoiceWithLinkedPayments, dryRun: Boolean, error: Throwable, maybeAuditId: Option[AuditId]): F[Unit] = {
    logFailure(InvoiceAndPayments(invoice = invoiceWithLinkedPayments.invoice, payments = invoiceWithLinkedPayments.linkedPayments), dryRun, error, maybeAuditId)
  }

  def logFailure(invoice: Invoice, payment: Payment, dryRun: Boolean, error: Throwable): F[Unit] = {
    logFailure(InvoiceAndPayments(invoice = invoice, payments = List(payment)), dryRun, error, None)
  }

  def logFailure(customer: CustomerRef, docNumber: DocNumber, dryRun: Boolean, error: Throwable): F[Unit] =
    logger.debug(s"$CustomerUrlPrefix=${customer.value},${docNumber.value},,,,,,,,false,false,$dryRun,${reformatError(error.getMessage)},$now,,,,")
}

object PaymentLinkerCsvLogger {
  def apply[F[_] : Async](): PaymentLinkerCsvLogger[F] = {
    val logger = Slf4jLogger.getLogger[F]
    new PaymentLinkerCsvLogger[F](logger)
  }

  val Header = "Customer,DocNumber,Invoice,AuditRecord,Payments,Balance Reductions In Audit Record,Payment Amounts,Invoice Balance,Payments total,Audit Record Payment Total,balance Paid in Full,success,dryRun,errorMsg,timestamp,Payment Dates,Min Payment Date,Max Payment Date,Payment 6+ months old"
  val CsvFilePath: Path = Paths.get("logs/payments.csv")
}
