package com.jcube.quickbooks.services

import cats.effect.kernel.Async
import cats.implicits.{catsSyntaxApplicativeError, catsSyntaxApplicativeErrorId, catsSyntaxApplicativeId, catsSyntaxFlatMapOps, toFlatMapOps, toFunctorOps, toTraverseOps}
import cats.{Applicative, Parallel}
import com.jcube.quickbooks.model.GeneralError
import com.jcube.quickbooks.model.online.{Invoice, InvoicesAndPayments}
import com.jcube.quickbooks.reporting.PaymentLinkerCsvLogger
import com.jcube.quickbooks.syntax.traversableSyntax
import io.circe.syntax.EncoderOps
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger

trait PaymentLinker[F[_]] {
  /**
   *
   * List of tuples of the auditId that the invoice was restored from.
   */
  //def linkToInvoices(ids: List[InvoiceWithAuditId]): F[List[InvoiceAndPayments]]

  def linkPaymentsToInvoices(invoices: List[Invoice]): F[List[InvoicesAndPayments]]
}

class PaymentLinkerInterpreter[F[_] : Async : Parallel](
                                                         auditRecordService: AuditRecordService[F],
                                                         paymentService: PaymentService[F],
                                                         paymentsProvider: UnappliedPaymentsProvider[F],
                                                         dryRun: Boolean,
                                                         csvLogger: PaymentLinkerCsvLogger[F]
                                                       ) extends PaymentLinker[F] {
  private val logger: Logger[F] = Slf4jLogger.getLogger[F]

  /*  def linkToInvoices(ids: List[InvoiceWithAuditId]): F[List[InvoiceAndPayments]] =
      ids.flatTraverse {
        case InvoiceWithAuditId(maybeInvoice, auditId) =>
          maybeInvoice.map(invoice => linkPaymentsToInvoice(auditRecordService, paymentService, paymentsProvider, invoice, auditId).map(_ :: Nil))
            .getOrElse {
              csvLogger.logFailure(auditId, maybeInvoice, GeneralError(s"Failed to link payments to invoice, no invoiceId found for auditId ${auditId.value}")) >> List.empty[InvoiceAndPayments].pure[F]
            }
      }

    private def linkPaymentsToInvoice(auditRecordService: AuditRecordService[F],
                                      paymentService: PaymentService[F],
                                      paymentsProvider: UnappliedPaymentsProvider[F],
                                      invoice: Invoice,
                                      auditId: What.AuditId): F[InvoiceAndPayments] = {
      val invoiceIdAndPaymentsF = for {
        invoiceId <- invoice.pure.map(_.Id).flatMap(_.liftTo[F](GeneralError(s"InvoiceId was empty for $invoice")))
        maybeAuditRecords <- auditRecordService.getDeletedRecord(auditId, ZonedDateTime.now)
        auditRecords <- maybeAuditRecords.map(_.pure).getOrElse(GeneralError(s"Audit Record not found for $auditId").raiseError)
        paymentsToLink <- paymentsProvider(auditRecords.logs, invoice)
        paymentsWithLinkedInvoice <- paymentsToLink.map(_.withLinkedInvoice(invoiceId)).sequence
        _ <- logger.debug(s"Linking payments ${paymentsWithLinkedInvoice.map(_.Id)} to invoice ${invoice.Id}, auditId ${auditId.value}")
        _ <- if (dryRun) Applicative[F].unit else paymentService.update(paymentsWithLinkedInvoice)
        _ <- csvLogger.log(auditRecords.logs.headOption.flatMap(_.what.entity.TRANSACTION.map(_.contactId)), invoiceId, invoice, auditId, paymentsWithLinkedInvoice)
      } yield InvoiceAndPayments(invoice, paymentsWithLinkedInvoice)

      invoiceIdAndPaymentsF
        .recoverWith {
          case error =>
            logger.warn(error)(s"Failed to link payments to invoice ${invoice.Id}, auditId ${auditId.value}") >>
              csvLogger.logFailure(auditId, invoice.some, error) >>
              InvoiceAndPayments(invoice, List.empty).pure
        }
    }*/

  def linkPaymentsToInvoices(invoices: List[Invoice]): F[List[InvoicesAndPayments]] =
    for {
      invoicesWithMatchingUnappliedPayments <- paymentsProvider.retrieveUnappliedPayments(invoices)
      paymentsLinkedToInvoices <- invoicesWithMatchingUnappliedPayments.traverse { case invoicesWithUnappliedPayments@InvoicesAndPayments(invoice, payments) =>
        invoice.Id.map { invoiceId =>
            payments.traverse { payment =>
              payment.withLinkedInvoice(invoiceId)
            }.map { linkedPayments =>
              InvoicesAndPayments(invoice, linkedPayments)
            }
          }.getOrElse(GeneralError(s"InvoiceId empty for invoice $invoice").raiseError[F, InvoicesAndPayments])
          .recoverWith {
            case error =>
              logger.warn(error)(s"Failed to link payments ${payments.map(_.Id)} to invoice ${invoice.Id.getOrElse("unknown")}, skipping this invoice.") >>
                csvLogger.logFailure(invoicesWithUnappliedPayments, error) >>
                invoicesWithUnappliedPayments.pure[F]
          }
      }
      _ <- if (dryRun) noopUpdatePayments(paymentsLinkedToInvoices) else updatePayments(paymentsLinkedToInvoices)
    } yield paymentsLinkedToInvoices

  private def noopUpdatePayments(invoicesAndPayments: List[InvoicesAndPayments]): F[Unit] =
    invoicesAndPayments.traverse { invoiceAndPayments =>
      csvLogger.log(invoiceAndPayments)
    }.map(_.void)
  
  private def updatePayments(invoicesAndPayments: List[InvoicesAndPayments]): F[Unit] =
    invoicesAndPayments.traverse { case invoiceAndPayments@InvoicesAndPayments(invoice, payments) =>

        payments.safeParTraverse(3) { payment =>
          //if(invoiceAndPayments.balancePaidInFull) {
            paymentService.update(payment) >> csvLogger.log(invoiceAndPayments)
              .recoverWith {
                case error =>
                  logger.error(error)(s"Failed to update payment ${payment.Id} for invoice ${invoice.Id.getOrElse("unknown")} during updatePayments.") >>
                    csvLogger.logFailure(invoiceAndPayments, error)
                  Applicative[F].unit
              }
//          }
//          else
//            logger.info(s"Not updating payment ${payment.Id.value} since the invoice balance for ${invoice.Id} was not paid in full.")
        }.void

    }.map(_.void)
}

object PaymentLinker {
  def apply[F[_] : Async : Parallel](
                                      auditRecordService: AuditRecordService[F],
                                      paymentService: PaymentService[F],
                                      paymentsProvider: UnappliedPaymentsProvider[F],
                                      isDryRun: Boolean,
                                      csvLogger: PaymentLinkerCsvLogger[F]): PaymentLinker[F] =
    new PaymentLinkerInterpreter[F](auditRecordService, paymentService, paymentsProvider, isDryRun, csvLogger)
}
