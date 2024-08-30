package com.jcube.quickbooks.services

import cats.MonadThrow
import cats.effect.kernel.Async
import cats.implicits.{catsSyntaxApplicativeError, catsSyntaxApplicativeId, catsSyntaxFlatMapOps, toFlatMapOps, toFunctorOps, toTraverseOps}
import com.jcube.quickbooks.model.audit.What
import com.jcube.quickbooks.model.online.Invoice.InvoiceId
import com.jcube.quickbooks.model.online.{InvoiceIdWithAuditId, Payment}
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
                                              paymentsProvider: UnappliedPaymentsProvider[F]
                                            ) extends PaymentLinker[F] {
  private val logger: Logger[F] = Slf4jLogger.getLogger[F]
  private val idLogger: Logger[F] = Slf4jLogger.getLoggerFromName[F]("com.jcube.quickbooks.services.PaymentLinker.idLogger")

  idLogger.info("Invoice Id, Audit Id, Payment Ids, Failure Message")

  override def linkToInvoices(ids: List[InvoiceIdWithAuditId]): F[List[InvoiceIdAndPayment]] =
    ids.traverse { case InvoiceIdWithAuditId(invoiceId, auditId) =>
      linkPaymentsToInvoice(auditRecordService, paymentService, paymentsProvider, invoiceId, auditId)
    }

  private def linkPaymentsToInvoice(auditRecordService: AuditRecordService[F],
                                    paymentService: PaymentService[F],
                                    paymentsProvider: UnappliedPaymentsProvider[F],
                                    invoiceId: InvoiceId, auditId: What.AuditId): F[InvoiceIdAndPayment] = {
    val invoiceIdAndPaymentsF = for {
      auditRecords <- auditRecordService.getDeletedRecord(auditId, ZonedDateTime.now)
      paymentsToLink <- paymentsProvider(auditRecords.logs)
      payments <- paymentsToLink.map(_.withLinkedInvoice(invoiceId)).sequence
      _ <- paymentService.update(payments)
      _ <- idLogger.info(s"${invoiceId.value},${auditId.value},${payments.map(_.Id.value).mkString(";")},")
    } yield InvoiceIdAndPayment(invoiceId, payments)

    invoiceIdAndPaymentsF
      .recoverWith {
        case error =>
          logger.warn(error)(s"Failed to link payments to invoice ${invoiceId.value}, auditId ${auditId.value}") >>
            idLogger.info(s"${invoiceId.value},${auditId.value},,${error.getCause}") >> InvoiceIdAndPayment(invoiceId, List.empty).pure
      }
  }
}

object PaymentLinker {
  def apply[F[_] : Async](
                           auditRecordService: AuditRecordService[F],
                           paymentService: PaymentService[F],
                           paymentsProvider: UnappliedPaymentsProvider[F]): PaymentLinker[F] =
    new PaymentLinkerInterpreter[F](auditRecordService, paymentService, paymentsProvider)
}

private case class InvoiceIdAndPayment(invoiceId: InvoiceId, payment: List[Payment])
