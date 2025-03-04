package com.jcube.quickbooks.services

import cats.effect.kernel.Async
import cats.implicits.{catsSyntaxApplicativeError, catsSyntaxApplicativeErrorId, catsSyntaxApplicativeId, catsSyntaxFlatMapOps, toFlatMapOps, toFunctorOps, toTraverseOps}
import cats.{Applicative, Parallel}
import com.jcube.quickbooks.model.GeneralError
import com.jcube.quickbooks.model.online.{Invoice, InvoiceAndPayments}
import com.jcube.quickbooks.reporting.PaymentLinkerCsvLogger
import io.circe.syntax.EncoderOps
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger

trait PaymentLinker[F[_]] {
  /**
   *
   * List of tuples of the auditId that the invoice was restored from.
   */
  //def linkToInvoices(ids: List[InvoiceWithAuditId]): F[List[InvoiceAndPayments]]

  def linkPaymentsToInvoices(invoices: List[Invoice]): F[List[InvoiceAndPayments]]
}

class PaymentLinkerInterpreter[F[_] : Async : Parallel](
                                                         paymentService: PaymentService[F],
                                                         paymentsProvider: UnappliedPaymentsProvider[F],
                                                         dryRun: Boolean,
                                                         csvLogger: PaymentLinkerCsvLogger[F]
                                                       ) extends PaymentLinker[F] {
  private val logger: Logger[F] = Slf4jLogger.getLogger[F]


  def linkPaymentsToInvoices(invoices: List[Invoice]): F[List[InvoiceAndPayments]] =
    for {
      invoicesWithMatchingUnappliedPayments <- paymentsProvider.retrieveUnappliedPayments(invoices)
      paymentsLinkedToInvoices <- invoicesWithMatchingUnappliedPayments.traverse { case invoicesWithUnappliedPayments@InvoiceAndPayments(invoice, payments) =>
        invoice.Id.map { invoiceId =>
            payments.traverse { payment =>
              payment.withLinkedInvoice(invoiceId) //link payment to the invoice
            }.map { linkedPayments =>
              InvoiceAndPayments(invoice, linkedPayments)
            }
          }.getOrElse(GeneralError(s"InvoiceId empty for invoice $invoice").raiseError[F, InvoiceAndPayments])
          .recoverWith {
            case error =>
              logger.warn(error)(s"Failed to link payments ${payments.map(_.Id)} to invoice ${invoice.Id.getOrElse("unknown")}, skipping this invoice.") >>
                csvLogger.logFailure(invoicesWithUnappliedPayments, error) >>
                invoicesWithUnappliedPayments.pure[F]
          }
      }
      _ <- if (dryRun) noopUpdatePayments(paymentsLinkedToInvoices) else updatePaymentsWithLinkedInvoice(paymentsLinkedToInvoices)
    } yield paymentsLinkedToInvoices

  private def noopUpdatePayments(invoicesAndPayments: List[InvoiceAndPayments]): F[Unit] =
    invoicesAndPayments.traverse { invoiceAndPayments =>
      csvLogger.log(invoiceAndPayments)
    }.map(_.void)

  private def updatePaymentsWithLinkedInvoice(invoicesAndPayments: List[InvoiceAndPayments]): F[Unit] =
    invoicesAndPayments.traverse { case invoiceAndPayments@InvoiceAndPayments(invoice, payments) =>
      payments.traverse { payment =>
        val updatedPaymentResult = for {
          _ <- paymentService.update(payment)
          _ <- csvLogger.log(invoiceAndPayments)
        } yield ()

        updatedPaymentResult.recoverWith {
          case error =>
            logger.error(error)(s"Failed to update payment ${payment.Id} for invoice ${invoice.Id.getOrElse("unknown")} during updatePaymentsWithLinkedInvoice.") >>
              csvLogger.logFailure(invoice, payment, error) >> Applicative[F].unit
        }
      }.void
    }.map(_.void)
}

object PaymentLinker {
  def apply[F[_] : Async : Parallel](
                                      paymentService: PaymentService[F],
                                      paymentsProvider: UnappliedPaymentsProvider[F],
                                      isDryRun: Boolean,
                                      csvLogger: PaymentLinkerCsvLogger[F]): PaymentLinker[F] =
    new PaymentLinkerInterpreter[F](paymentService, paymentsProvider, isDryRun, csvLogger)
}
