package com.jcube.quickbooks.services

import cats.Parallel
import cats.effect.kernel.Async
import cats.implicits.{catsSyntaxApplicativeError, catsSyntaxApplicativeErrorId, catsSyntaxApplicativeId, catsSyntaxFlatMapOps, catsSyntaxOptionId, toFlatMapOps, toFunctorOps, toTraverseOps}
import com.jcube.quickbooks.model.GeneralError
import com.jcube.quickbooks.model.online.{Deposit, Invoice, InvoiceAndPayments, InvoiceWithAuditId, InvoiceWithLinkedPayments, InvoiceWithUnappliedAndAuditPayments, Payment}
import com.jcube.quickbooks.reporting.PaymentLinkerCsvLogger
import io.circe.syntax.EncoderOps
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger

trait PaymentLinker[F[_]] {
  /**
   * Links payments to the corresponding invoices by matching relevant details between them.
   * Returns a combined list containing invoices and their associated payments.
   *
   * @param invoices A list of invoices to which payments need to be linked.
   * @return Returns a list of InvoiceAndPayments objects where each invoice includes its linked payments.
   */
  def linkPaymentsToInvoicesUsingBalanceAmount(invoices: List[InvoiceWithAuditId]): F[List[InvoiceWithLinkedPayments]]

  def linkPaymentsToInvoicesUsingAuditRecord(invoices: List[InvoiceWithAuditId]): F[List[InvoiceWithLinkedPayments]]
}

class PaymentLinkerInterpreter[F[_] : Async : Parallel](
                                                         paymentService: PaymentService[F],
                                                         paymentsProvider: UnappliedPaymentsProvider[F],
                                                         dryRun: Boolean,
                                                         csvLogger: PaymentLinkerCsvLogger[F]
                                                       ) extends PaymentLinker[F] {
  private val logger: Logger[F] = Slf4jLogger.getLogger[F]

  def linkPaymentsToInvoicesUsingBalanceAmount(invoicesWithAuditId: List[InvoiceWithAuditId]): F[List[InvoiceWithLinkedPayments]] =
    for {
      invoicesWithMatchingUnappliedPayments <- paymentsProvider.findUnappliedPaymentsByInvoiceBalance(invoicesWithAuditId)
      paymentsLinkedToInvoices <- invoicesWithMatchingUnappliedPayments.traverse { case invoiceAndPayments@InvoiceAndPayments(invoice, payments) =>
        invoice.Id.map { invoiceId =>
            payments.traverse {
                _.withLinkedInvoice(invoiceId)
              } //link payment to the invoice
              .map { linkedPayments =>
                InvoiceWithLinkedPayments(invoice, linkedPayments).some
              }
          }.getOrElse(GeneralError(s"InvoiceId empty for invoice $invoice").raiseError[F, Option[InvoiceWithLinkedPayments]])
          .flatTap(_ => csvLogger.log(invoiceAndPayments, dryRun))
          .recoverWith {
            case error =>
              logger.warn(error)(s"Failed to link payments ${payments.map(_.Id)} to invoice ${invoice.Id.getOrElse("unknown")}, skipping this invoice.") >>
                csvLogger.logFailure(invoiceAndPayments, dryRun, error, None) >>
                Option.empty[InvoiceWithLinkedPayments].pure[F]
          }
      }.map(_.flatten)
      _ <- updatePaymentsWithLinkedInvoices(paymentsLinkedToInvoices)
    } yield paymentsLinkedToInvoices

  def linkPaymentsToInvoicesUsingAuditRecord(invoicesWithAuditId: List[InvoiceWithAuditId]): F[List[InvoiceWithLinkedPayments]] =
    for {
      invoicesWithMatchingUnappliedPayments <- paymentsProvider.findUnappliedPaymentsByAuditRecord(invoicesWithAuditId)
      paymentsLinkedToInvoices <- invoicesWithMatchingUnappliedPayments.traverse { case invoiceAndAuditPayments@InvoiceWithUnappliedAndAuditPayments(invoice, payments, _, _) =>
        invoice.Id.map { invoiceId =>
            payments.traverse {
                _.withLinkedInvoice(invoiceId)
              } //link payment to the invoice
              .map { linkedPayments =>
                InvoiceWithLinkedPayments(invoice, linkedPayments).some
              }
          }.getOrElse(GeneralError(s"InvoiceId empty for invoice $invoice").raiseError[F, Option[InvoiceWithLinkedPayments]])
          .flatTap { _ =>csvLogger.log(invoiceAndAuditPayments, dryRun)} // todo this should occur after successful update of payments
          .recoverWith {
            case error =>
              logger.warn(error)(s"Failed to link payments ${payments.map(_.Id)} to invoice ${invoice.Id.getOrElse("unknown")}, skipping this invoice.") >>
                csvLogger.logFailure(invoiceAndAuditPayments, dryRun, error) >>
                Option.empty[InvoiceWithLinkedPayments].pure[F]
          }
      }.map(_.flatten)
      _ <- updatePaymentsWithLinkedInvoices(paymentsLinkedToInvoices)
    } yield paymentsLinkedToInvoices

  /**
   * Updates payments with their linked invoices by processing the provided list
   * of `InvoiceWithLinkedPayments`. For each payment, attempts to fetch an associated
   * deposit, and depending on the existence of a deposit, performs either a dry-run
   * behavior or updates the payment with the linked invoice and deposit information.
   *
   * @param invoiceAndLinkedPaymentsList A list of `InvoiceWithLinkedPayments` containing invoices
   *                                     and their associated payments to be updated with linked invoices.
   * @return A context-dependent effect `F[Unit]`, completing when all updates or relevant actions
   *         have been performed or skipped in case of a dry-run.
   */
  private def updatePaymentsWithLinkedInvoices(invoiceAndLinkedPaymentsList: List[InvoiceWithLinkedPayments]): F[Unit] =
    invoiceAndLinkedPaymentsList.traverse { case invoiceWithLinkedPayments@InvoiceWithLinkedPayments(invoice, linkedPayments) =>
      linkedPayments.traverse { linkedPayment => {
        if (dryRun) dryRunBehavior(linkedPayment, Option.empty[Deposit], invoice)
        else paymentService.update(linkedPayment)
      }.onError { case error =>
        logger.error(error)(s"Failed to update payment ${linkedPayment.Id} for invoice ${invoice.Id.getOrElse("unknown")} during updatePaymentsWithLinkedInvoice.")
      }
      }.void.recoverWith {
        case error => csvLogger.logFailure(invoiceWithLinkedPayments, dryRun, error)
      }
    }.void

  private def dryRunBehavior(payment: Payment, deposit: Option[Deposit], invoice: Invoice) = {
    for {
      /*_ <- deposit.map { deposit =>
        logger.debug(s"Would have unlinked deposit ${deposit.Id.value} from payment ${payment.Id.value}") >> depositLogger.log(payment.Id, deposit)
      }.getOrElse(Applicative[F].unit)*/
      _ <- logger.debug(s"Would have updated payment ${payment.Id} with linked invoice ${invoice.Id.getOrElse("unknown")}: ${payment.asJson.noSpaces}")
      /*      _ <- deposit.map { deposit =>
              logger.debug(s"Would have relinked deposit ${deposit.Id} with payment ${payment.Id.value}")
            }.getOrElse(Applicative[F].unit)*/
    } yield ()
  }
}

object PaymentLinker {
  def apply[F[_] : Async : Parallel](
                                      paymentService: PaymentService[F],
                                      paymentsProvider: UnappliedPaymentsProvider[F],
                                      isDryRun: Boolean,
                                      csvLogger: PaymentLinkerCsvLogger[F]): PaymentLinker[F] =
    new PaymentLinkerInterpreter[F](paymentService, paymentsProvider, isDryRun, csvLogger)
}
