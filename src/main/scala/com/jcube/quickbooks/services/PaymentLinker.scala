package com.jcube.quickbooks.services

import cats.effect.kernel.Async
import cats.implicits.{catsSyntaxApplicativeError, catsSyntaxApplicativeErrorId, catsSyntaxApplicativeId, catsSyntaxFlatMapOps, catsSyntaxOptionId, toFlatMapOps, toFunctorOps, toTraverseOps}
import cats.{Applicative, Parallel}
import com.jcube.quickbooks.model.GeneralError
import com.jcube.quickbooks.model.online.Deposit.{DepositId, DepositLineDetail, DetailType}
import com.jcube.quickbooks.model.online.Payment.TxnType
import com.jcube.quickbooks.model.online.{Deposit, Invoice, InvoiceAndPayments, InvoiceWithLinkedPayments, Payment}
import com.jcube.quickbooks.reporting.{DepositLogger, PaymentLinkerCsvLogger}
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
  def linkPaymentsToInvoices(invoices: List[Invoice]): F[List[InvoiceWithLinkedPayments]]
}

class PaymentLinkerInterpreter[F[_] : Async : Parallel](
                                                         paymentService: PaymentService[F],
                                                         depositService: DepositService[F],
                                                         paymentsProvider: UnappliedPaymentsProvider[F],
                                                         dryRun: Boolean,
                                                         csvLogger: PaymentLinkerCsvLogger[F],
                                                         depositLogger: DepositLogger[F]
                                                       ) extends PaymentLinker[F] {
  private val logger: Logger[F] = Slf4jLogger.getLogger[F]

  def linkPaymentsToInvoices(invoices: List[Invoice]): F[List[InvoiceWithLinkedPayments]] =
    for {
      invoicesWithMatchingUnappliedPayments <- paymentsProvider.retrieveUnappliedPayments(invoices)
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
                csvLogger.logFailure(invoiceAndPayments, dryRun, error) >>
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

  /**
   * Updates a payment with a linked deposit based on the provided existing deposit and invoice.
   * Handles unlinking and relinking operations to ensure the payment and deposit are correctly updated.
   *
   *
   * If an error occurs during the update process, the deposit is relinked with the payment to maintain consistency.
   *
   * @param payment         The payment object to be updated with the linked deposit.
   * @param existingDeposit The deposit object that is linked to the payment.
   * @param invoice         The invoice associated with the payment being updated.
   * @return A context-dependent effect `F[Unit]` that completes when the payment has been updated with the linked deposit.
   */
  private def updatePaymentWithLinkedDeposit(payment: Payment, existingDeposit: Deposit, invoice: Invoice): F[Unit] = {
    for {
      _ <- unlinkDepositFromPayment(payment, existingDeposit)
      _ <- paymentService.update(payment).onError { case error =>
        logger.warn(error)(s"Failed to update payment with linked invoice. Reverting Deposit ${existingDeposit.asJson.noSpaces}") >>
          relinkDepositWithPayment(existingDeposit).void
      }
      _ <- logger.debug(s"Updated payment ${payment.Id} with linked invoice ${invoice.Id.getOrElse("unknown")}")
      _ <- relinkDepositWithPayment(existingDeposit)
      _ <- logger.debug(s"Relinked deposit ${existingDeposit.Id} with payment ${payment.Id.value}")
    } yield ()

    //    updatedPaymentResult.recoverWith {
    //      case error =>
    //        logger.error(error)(s"Failed to update payment ${payment.Id} for invoice ${invoice.Id.getOrElse("unknown")} during updatePaymentsWithLinkedInvoice.") >>
    //          csvLogger.logFailure(invoice, payment, dryRun, error) >> Applicative[F].unit
    //    }
  }

  private def unlinkDepositFromPayment(payment: Payment, existingDeposit: Deposit): F[Unit] = {
    for {
      _ <- depositLogger.log(payment.Id, existingDeposit)
      updatedDeposit = if (existingDeposit.Line.size > 1) linkDepositToAccount(existingDeposit) else existingDeposit.withoutPayment(payment.Id)
      //updatedDeposit = existingDeposit.withoutPayment(payment.Id)
      _ <- depositService.updateDeposit(updatedDeposit.toSparseDepositUpdate).void
      _ <- logger.debug(s"Unlinked deposit ${existingDeposit.Id.value} from payment ${payment.Id.value}")
    } yield ()
  }.onError {
    case _ =>
      logger.error(s"Failed to unlink deposit ${existingDeposit.Id.value} from payment ${payment.Id.value}")
  }

  /**
   * Quickbooks does not allow us to remove a linked payment if it is the only one .  So as a workaround we will temporarily link the deposit to an account
   *
   * @param deposit
   * @return
   */
  private def linkDepositToAccount(deposit: Deposit): Deposit = {
    deposit.copy(Line = deposit.Line.headOption.map { line =>
      line.copy(LinkedTxn = None, DetailType = Some(DetailType.DepositLineDetail), DepositLineDetail = Some(DepositLineDetail("")))

    }.toList)
  }

  private def fetchDepositForPayment(payment: Payment): F[Option[Deposit]] = {
    val maybeDepositId = payment.LinkedTxn.flatMap(_.find(_.TxnType == TxnType.Deposit)).map(_.TxnId)

    maybeDepositId match {
      case Some(depositIdStr) => depositService.getDeposit(DepositId(depositIdStr)).map(_.some)
      case None => Option.empty[Deposit].pure
    }
  }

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

  /**
   * Relinks a deposit with its updated sync token by fetching the latest deposit information
   * and updating the deposit with new data as necessary.
   *
   * @param oldDeposit The deposit object (with possibly outdated sync token) to be relinked.
   * @return A context-dependent effect `F[Deposit]` containing the updated deposit after relinking.
   */
  private def relinkDepositWithPayment(oldDeposit: Deposit): F[Deposit] =
    depositService.getDeposit(oldDeposit.Id).map(_.SyncToken)
      .flatMap(syncTkn => depositService.updateDeposit(oldDeposit.copy(SyncToken = syncTkn).toSparseDepositUpdate))

}

object PaymentLinker {
  def apply[F[_] : Async : Parallel](
                                      paymentService: PaymentService[F],
                                      depositService: DepositService[F],
                                      paymentsProvider: UnappliedPaymentsProvider[F],
                                      isDryRun: Boolean,
                                      csvLogger: PaymentLinkerCsvLogger[F],
                                      depositLogger: DepositLogger[F]): PaymentLinker[F] =
    new PaymentLinkerInterpreter[F](paymentService, depositService, paymentsProvider, isDryRun, csvLogger, depositLogger)
}
