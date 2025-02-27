package com.jcube.quickbooks.services

import cats.effect.kernel.Async
import cats.implicits.{toFunctorOps, toTraverseOps}
import com.jcube.quickbooks.model.Config
import com.jcube.quickbooks.model.audit.Transaction.CustomerId
import com.jcube.quickbooks.model.online.Payment.PaymentId
import com.jcube.quickbooks.model.online.{CustomerRef, Payment, PaymentLine, PaymentQueryKey, PaymentQueryResponse, PaymentResponse}
import io.circe.{Decoder, Encoder}

import java.time.LocalDate

trait PaymentService[F[_]] {
  def get(id: PaymentId): F[PaymentResponse]

  def query(key: PaymentQueryKey): F[PaymentQueryResponse]

  def query(asOfDate: LocalDate, customerId: CustomerRef): F[PaymentQueryResponse]

  def update(updatedPayment: Payment): F[Unit]

  // todo should this be best-effort instead of giving up on the first error?
  //def update(lines: List[SlimPayment]): F[Unit]

  def update(payment: Payment, line: PaymentLine): F[Unit]

  def update(payments: List[Payment]): F[Unit]
}

object PaymentService {
  def apply[F[_] : Async](cfg: Config)(implicit decoder: Decoder[PaymentResponse],
                                       queryResponseDecoder: Decoder[PaymentQueryResponse],
                                       encoder: Encoder[Payment]): PaymentService[F] = new RestService[F] with PaymentService[F] {
    override protected def config: Config = cfg

    override def get(id: PaymentId): F[PaymentResponse] = get(cfg.paymentUrl.addPath(id.value))

    override def update(updatedPayment: Payment): F[Unit] = post[Payment](updatedPayment, cfg.paymentUrl)

//    override def update(lines: List[SlimPayment]): F[Unit] = {
//      lines.traverse { case SlimPayment(paymentId, paymentLine) =>
//        get(paymentId).flatMap { existingPaymentResponse =>
//          val updatedPayment = existingPaymentResponse.Payment.copy(Line = existingPaymentResponse.Payment.Line :+ paymentLine)
//          update(updatedPayment)
//        }
//      }.void
//    }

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
  }
}

