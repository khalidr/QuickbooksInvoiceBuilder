package com.jcube.quickbooks.services

import cats.Applicative
import cats.effect.kernel.Async
import cats.implicits.{catsSyntaxApplicativeError, catsSyntaxApplicativeErrorId, catsSyntaxApplicativeId, catsSyntaxFlatMapOps, catsSyntaxOptionId, toFlatMapOps, toFunctorOps, toTraverseOps}
import com.jcube.quickbooks.model.GeneralError
import com.jcube.quickbooks.model.audit.What
import com.jcube.quickbooks.model.online.Invoice.InvoiceId
import com.jcube.quickbooks.model.online.{InvoiceIdWithAuditId, Payment}
import com.jcube.quickbooks.reporting.PaymentLinkerCsvLogger
import io.circe.syntax.EncoderOps
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger

import java.time.ZonedDateTime

trait PaymentLinker[F[_]] {
  /**
   *
   * List of tuples of the auditId that the invoice was restored from.
   */
  def linkToInvoices(ids: List[InvoiceIdWithAuditId]): F[List[InvoiceIdAndPayment]]
}

class PaymentLinkerInterpreter[F[_] : Async](
                                              auditRecordService: AuditRecordService[F],
                                              paymentService: PaymentService[F],
                                              paymentsProvider: UnappliedPaymentsProvider[F],
                                              dryRun: Boolean
                                            ) extends PaymentLinker[F] {
  private val logger: Logger[F] = Slf4jLogger.getLogger[F]
  private val csvLogger = PaymentLinkerCsvLogger()

  override def linkToInvoices(ids: List[InvoiceIdWithAuditId]): F[List[InvoiceIdAndPayment]] =
    ids.flatTraverse { case InvoiceIdWithAuditId(maybeInvoiceId, auditId) =>
      maybeInvoiceId.map(invoiceId => linkPaymentsToInvoice(auditRecordService, paymentService, paymentsProvider, invoiceId, auditId).map(_ :: Nil))
        .getOrElse {
          csvLogger.logFailure(auditId, InvoiceId(""), GeneralError(s"Failed to link payments to invoice, no invoiceId found for auditId ${auditId.value}")) >> List.empty[InvoiceIdAndPayment].pure[F]
        }
    }

  private def linkPaymentsToInvoice(auditRecordService: AuditRecordService[F],
                                    paymentService: PaymentService[F],
                                    paymentsProvider: UnappliedPaymentsProvider[F],
                                    invoiceId: InvoiceId,
                                    auditId: What.AuditId): F[InvoiceIdAndPayment] = {
    val invoiceIdAndPaymentsF = for {
      maybeAuditRecords <- auditRecordService.getDeletedRecord(auditId, ZonedDateTime.now)
      auditRecords <- maybeAuditRecords.map(_.pure).getOrElse(GeneralError(s"Audit Record not found for $auditId").raiseError)
      paymentsToLink <- paymentsProvider(auditRecords.logs)
      payments <- paymentsToLink.map(_.withLinkedInvoice(invoiceId)).sequence
      _ <- {
        logger.debug(s"Linking payments ${payments.map(_.Id)} to invoice ${invoiceId.value}, auditId ${auditId.value}")
      }
      _ <- if (dryRun) Applicative[F].unit else paymentService.update(payments)
      _ <- csvLogger.log(auditRecords.logs.headOption.flatMap(_.what.entity.TRANSACTION.map(_.contactId)), invoiceId, auditId, payments.map(_.Id))
    } yield InvoiceIdAndPayment(invoiceId, payments)

    invoiceIdAndPaymentsF
      .recoverWith {
        case error =>
          logger.warn(error)(s"Failed to link payments to invoice ${invoiceId.value}, auditId ${auditId.value}") >>
            csvLogger.logFailure(auditId, invoiceId, error) >>
            InvoiceIdAndPayment(invoiceId, List.empty).pure
      }
  }
}

object PaymentLinker {
  def apply[F[_] : Async](
                           auditRecordService: AuditRecordService[F],
                           paymentService: PaymentService[F],
                           paymentsProvider: UnappliedPaymentsProvider[F],
                           isDryRun: Boolean): PaymentLinker[F] =
    new PaymentLinkerInterpreter[F](auditRecordService, paymentService, paymentsProvider, isDryRun)
}

case class InvoiceIdAndPayment(invoiceId: InvoiceId, payment: List[Payment])
