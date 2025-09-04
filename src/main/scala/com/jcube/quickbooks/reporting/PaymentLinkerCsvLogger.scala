package com.jcube.quickbooks.reporting

import cats.effect.kernel.Async
import com.jcube.quickbooks.model.audit.What.AuditId
import com.jcube.quickbooks.model.online.Invoice.DocNumber
import com.jcube.quickbooks.model.online.{CustomerRef, Invoice, InvoiceAndPayments, InvoiceWithLinkedPayments, InvoiceWithUnappliedAndAuditPayments, Payment}
import com.jcube.quickbooks.reporting.PaymentLinkerCsvLogger.{CsvFilePath, CsvLine, Header}
import com.jcube.quickbooks.services.UnappliedPaymentsProvider.PotentialPayment
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger

import java.nio.file.{Path, Paths}
import java.time.LocalDate

class PaymentLinkerCsvLogger[F[_]](logger: Logger[F]) extends CsvLogger {

  writeHeader(CsvFilePath, Header)

  def log(invoicesWithUnappliedPayments: InvoiceAndPayments, dryRun: Boolean): F[Unit] = {
    val InvoiceAndPayments(invoice, payments) = invoicesWithUnappliedPayments

    logLine(
      CsvLine.create(invoice, payments, Nil, None, dryRun)
    )
  }

  def log(invoiceWithUnappliedAndAuditPayments: InvoiceWithUnappliedAndAuditPayments, dryRun: Boolean): F[Unit] = {
    val InvoiceWithUnappliedAndAuditPayments(invoice, payments, auditPayments, auditId) = invoiceWithUnappliedAndAuditPayments

    logLine(
      CsvLine.create(invoice, payments, auditPayments, Some(auditId), dryRun)
    )
  }

  def logFailure(invoicesWithUnappliedPayments: InvoiceAndPayments, dryRun: Boolean, error: Throwable, auditId: Option[AuditId]): F[Unit] = {
    val InvoiceAndPayments(invoice, payments) = invoicesWithUnappliedPayments

    logLine(
      CsvLine.createFailure(invoice.CustomerRef, invoice.DocNumber, auditId, dryRun, error, payments)
    )
  }

  def logFailure(invoicesWithUnappliedPayments: InvoiceWithUnappliedAndAuditPayments, dryRun: Boolean, error: Throwable): F[Unit] = {
    logLine(
      CsvLine.createFailure(invoicesWithUnappliedPayments, dryRun, error)
    )
  }

  def logFailure(invoiceWithLinkedPayments: InvoiceWithLinkedPayments, dryRun: Boolean, error: Throwable): F[Unit] = {
    logFailure(InvoiceAndPayments(invoice = invoiceWithLinkedPayments.invoice, payments = invoiceWithLinkedPayments.linkedPayments), dryRun, error, None)
  }

  def logFailure(customer: CustomerRef, docNumber: DocNumber, auditId: AuditId, dryRun: Boolean, error: Throwable): F[Unit] =
    logLine(
      CsvLine.createFailure(customerRef = customer, docNumber = docNumber, auditId = Some(auditId), dryRun = dryRun, error = error, Nil)
    )

  private def toPaymentUrl(payment: Payment): String = {
    s"$PaymentUrlPrefix=${payment.Id.value}"
  }

  private def toAuditUrl(auditId: AuditId): String = {
    s"$AuditUrlPrefix=${auditId.value}"
  }

  private def logLine(data: CsvLine): F[Unit] = {
    import data._
    //Customer,
    // DocNumber,
    // Invoice,
    // AuditRecord,
    // Payments,
    // Balance Reductions In Audit Record,
    // Payment Amounts,
    // Invoice Balance,
    // Payments total,
    // Audit Record Payment Total,
    // balance Paid in Full,
    // success,
    // dryRun,
    // errorMsg,
    // timestamp,
    // Payment Dates,
    // Min Payment Date,
    // Max Payment Date,
    // Payment 6+ months old
import com.jcube.quickbooks.reporting._
    logger.debug(
    s"${
      s"$CustomerUrlPrefix=${customer.value}"}," +
      s"${docNumber.value}," +
      s"${invoice.flatMap(_.invoiceUrl).getOrElse("")}," +
      s"${auditRecordId.map(_.toAuditUrl).getOrElse("")}," +
      s"${payments.map(toPaymentUrl).mkString(" ")}," +
      s"${balanceReductionsInAuditRecord.map(payment => s"${payment.date} ${payment.amount}").mkString(";")},"+
      s"${paymentAmounts.mkString(";")}," +
      s"${invoiceBalance.getOrElse("")}," +
      s"${paymentsTotal.getOrElse("")}," +
      s"${auditRecordPaymentTotal.getOrElse("")}," +
      s"$balancePaidInFull," +
      s"$success," +
      s"$dryRun," +
      s"${errorMsg.getOrElse("")}," +
      s"$now," +
      s"${paymentDates.mkString(";")}," +
      s"${minPaymentDate.getOrElse("")}," +
      s"${maxPaymentDate.getOrElse("")}," +
      s"${paymentsSixMonthsOld.mkString(";")}"
    )
  }
}

object PaymentLinkerCsvLogger {
  protected case class CsvLine(
                              customer: CustomerRef,
                              docNumber: DocNumber,
                              invoice: Option[Invoice],
                              auditRecordId: Option[AuditId],
                              payments: List[Payment],
                              balanceReductionsInAuditRecord: List[PotentialPayment],
                              balancePaidInFull: Boolean,
                              success: Boolean,
                              dryRun: Boolean,
                              errorMsg: Option[String],
                    ) {
    val paymentAmounts: List[Double] = payments.flatMap(_.UnappliedAmt)
    val invoiceBalance: Option[Double] = invoice.flatMap(_.Balance)
    val paymentsTotal: Option[Double] = Some(paymentAmounts.sum)
    val auditRecordPaymentTotal: Option[Double] = if(balanceReductionsInAuditRecord.nonEmpty) Some(balanceReductionsInAuditRecord.map(_.amount).sum) else None
    val paymentDates: List[LocalDate] = payments.flatMap(_.TxnDate)
    val minPaymentDate: Option[LocalDate] = paymentDates.minOption
    val maxPaymentDate: Option[LocalDate] = paymentDates.maxOption
    val paymentsSixMonthsOld: List[String] = {
      for {
        payment <- payments
        txnDate <- payment.TxnDate
        if txnDate.isAfter(invoice.flatMap(_.TxnDate).getOrElse(txnDate).plusMonths(6))
      } yield {
        s"$PaymentUrlPrefix=${payment.Id.value}"
      }
    }
  }

  object CsvLine {
    def createFailure(customerRef: CustomerRef, docNumber: DocNumber, auditId: Option[AuditId], dryRun: Boolean, error: Throwable, payments: List[Payment]): CsvLine =
      CsvLine(
        customer = customerRef,
        docNumber = docNumber,
        invoice = None,
        auditRecordId = auditId,
        payments = payments,
        balanceReductionsInAuditRecord = Nil,
        balancePaidInFull = false,
        success = false,
        dryRun = dryRun,
        errorMsg = Some(error.getMessage)
      )

    def createFailure(invoicesWithUnappliedAndAuditPayments: InvoiceWithUnappliedAndAuditPayments, dryRun: Boolean, error: Throwable): CsvLine = {
      val InvoiceWithUnappliedAndAuditPayments(invoice, payments, auditPayments, auditId) = invoicesWithUnappliedAndAuditPayments

      CsvLine(
        customer = invoice.CustomerRef,
        docNumber = invoice.DocNumber,
        invoice = Some(invoice),
        auditRecordId = Some(auditId),
        payments = payments,
        balanceReductionsInAuditRecord = auditPayments,
        balancePaidInFull = invoicesWithUnappliedAndAuditPayments.balancePaidInFull,
        success = false,
        dryRun = dryRun,
        errorMsg = Some(error.getMessage)
      )
    }

    def create(invoice: Invoice, payments: List[Payment], auditPayments: List[PotentialPayment], auditId: Option[AuditId], dryRun: Boolean): CsvLine =
      CsvLine(
        customer = invoice.CustomerRef,
        docNumber = invoice.DocNumber,
        invoice = Some(invoice),
        auditRecordId = auditId,
        payments = payments,
        balanceReductionsInAuditRecord = auditPayments,
        balancePaidInFull = InvoiceAndPayments(invoice, payments).balancePaidInFull,
        success = true,
        dryRun = dryRun,
        errorMsg = None
      )
  }

  def apply[F[_] : Async](): PaymentLinkerCsvLogger[F] = {
    val logger = Slf4jLogger.getLogger[F]
    new PaymentLinkerCsvLogger[F](logger)
  }

  val Header = "Customer,DocNumber,Invoice,AuditRecord,Payments,Balance Reductions In Audit Record,Payment Amounts,Invoice Balance,Payments total,Audit Record Payment Total,balance Paid in Full,success,dryRun,errorMsg,timestamp,Payment Dates,Min Payment Date,Max Payment Date,Payment 6+ months old"
  val CsvFilePath: Path = Paths.get("logs/payments.csv")
}
