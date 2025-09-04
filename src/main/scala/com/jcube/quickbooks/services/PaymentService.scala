package com.jcube.quickbooks.services

import cats.effect.kernel.Async
import cats.implicits.{catsSyntaxApplicativeErrorId, catsSyntaxFlatMapOps, toFlatMapOps, toFunctorOps, toTraverseOps}
import cats.{Applicative, Parallel}
import com.jcube.quickbooks.model.{Config, GeneralError}
import com.jcube.quickbooks.model.online.DeleteStatus.Deleted
import com.jcube.quickbooks.model.online.Payment.{PaymentId, PaymentLine, PaymentQueryKey, PaymentQueryResponse}
import com.jcube.quickbooks.model.online.{CustomerRef, DeletePaymentRequest, DeletePaymentResponse, Invoice, Payment, PaymentResponse, TxnType}
import com.jcube.quickbooks.syntax.traversableSyntax
import io.circe.{Decoder, Encoder}
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger

import java.time.LocalDate

trait PaymentService[F[_]] {
  def get(id: PaymentId): F[PaymentResponse]

  def get(ids: List[PaymentId]): F[List[Payment]]

  def query(key: PaymentQueryKey): F[PaymentQueryResponse]

  def query(asOfDate: LocalDate, customerId: CustomerRef): F[PaymentQueryResponse]

  def update(updatedPayment: Payment): F[Unit]

  // todo should this be best-effort instead of giving up on the first error?
  //def update(lines: List[SlimPayment]): F[Unit]

  def update(payment: Payment, line: PaymentLine): F[Unit]

  def update(payments: List[Payment]): F[Unit]

  def unlinkPaymentsFromInvoices(invoices: List[Invoice]): F[Unit]

  def delete(payment: Payment): F[Unit]
}

object PaymentService {
  def apply[F[_] : Async: Parallel](cfg: Config)(implicit decoder: Decoder[PaymentResponse],
                                       queryResponseDecoder: Decoder[PaymentQueryResponse],
                                       encoder: Encoder[Payment]): PaymentService[F] = new RestService[F] with PaymentService[F] {

    private implicit val logger: Logger[F] = Slf4jLogger.getLogger[F]

    override protected def config: Config = cfg

    override def get(id: PaymentId): F[PaymentResponse] = get(cfg.paymentUrl.addPath(id.value))

    override def update(updatedPayment: Payment): F[Unit] = post[Payment](updatedPayment, cfg.paymentUrl)

    override def get(ids: List[PaymentId]): F[List[Payment]] = {
      if (ids.isEmpty) {
        Applicative[F].pure(List.empty)
      } else {
        val idsParam = ids.map(id => s"'${id.value}'").mkString(",")
        val queryUrl = cfg.queryUrl
          .withParams("query" -> s"select * from Payment Where Id IN ($idsParam)")

        get[PaymentQueryResponse](queryUrl).map {
          _.QueryResponse.toList.flatMap(_.Payment)
        }
      }
    }

    override def query(key: PaymentQueryKey): F[PaymentQueryResponse] = {
      val queryUrl = cfg.queryUrl
        .withParams("query" -> s"select * from Payment Where CustomerRef='${key.customerRef.value}' and TxnDate >= '${key.onOrAfterDate.toString}' Order By TxnDate")

      get[PaymentQueryResponse](queryUrl)
    }

    override def query(onOrAfterDate: LocalDate, customerId: CustomerRef): F[PaymentQueryResponse] = {
      val queryUrl = cfg.queryUrl
        .withParams("query" -> s"select * from Payment Where CustomerRef='${customerId.value}' and TxnDate >= '${onOrAfterDate.toString}' Order By TxnDate")

      get[PaymentQueryResponse](queryUrl)
    }

    override def update(payment: Payment, line: PaymentLine): F[Unit] = {
      val updatedPayment = payment.copy(Line = payment.Line :+ line)
      update(updatedPayment)
    }

    override def update(payments: List[Payment]): F[Unit] = payments.traverse(update).void

    /**
     * Unlinks payments from the provided list of invoices.
     * For each invoice, attempts to find and unlink any associated payments.
     * Logs actions and errors as appropriate.
     *
     * @param invoices A list of invoices from which payments should be unlinked.
     * @return An effectful computation yielding Unit when all unlink operations are complete.
     */
    override def unlinkPaymentsFromInvoices(invoices: List[Invoice]): F[Unit] = {
      invoices.safeParTraverse(3) { invoice =>
        invoice.Id match {
          case Some(invoiceId) =>
            if (invoice.LinkedTxn.isEmpty) {
              logger.info(s"No linked transactions found for invoice ${invoice.DocNumber.value}, skipping unlinking payments.")
            } else
              invoice.LinkedTxn.map { linkedTxn =>
                if (linkedTxn.TxnType == TxnType.Payment) {
                  get(PaymentId(linkedTxn.TxnId)).flatMap { case PaymentResponse(payment, _) =>
                    val withoutLinkedInvoice = payment.Line.filterNot(_.LinkedTxn.exists(linkedTxn => linkedTxn.TxnType == TxnType.Invoice && linkedTxn.TxnId == invoiceId.value))
                    val updatedPayment = payment.copy(Line = withoutLinkedInvoice)

                    if (payment.Line != withoutLinkedInvoice) {
                      update(updatedPayment) >> logger.info(s"Unlinking payment ${payment.Id.value} from invoice ${invoice.DocNumber.value}")
                    } else {
                      logger.info(s"No linked invoice found for payment ${payment.Id.value}, skipping unlinking.")
                    }
                  }
                } else Applicative[F].unit
              }.sequence.map(_ => ())
          case None => logger.warn(s"Invoice ID is empty for invoice ${invoice.DocNumber.value}, skipping unlinking payments.") >> Applicative[F].unit
        }
      }.map(_.void)
    }

    override def delete(payment: Payment): F[Unit] = {
      val url = config.paymentUrl.addParams("operation" -> "delete")

      {
        for {
          syncToken <- payment.SyncToken
        } yield {
          post[DeletePaymentRequest, DeletePaymentResponse](DeletePaymentRequest(payment.Id, syncToken), url).flatMap { response =>
            response.Payment.status match {
              case Deleted => Applicative[F].unit
              case other => GeneralError(s"Payment with id ${payment.Id.value} and syncToken $syncToken was not deleted: $other").raiseError[F, Unit]
            }
          }
        }
      }.getOrElse(Applicative[F].unit)
    }
  }
}

