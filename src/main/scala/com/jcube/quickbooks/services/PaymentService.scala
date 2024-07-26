package com.jcube.quickbooks.services

import cats.effect.kernel.Async
import cats.implicits.{toFlatMapOps, toFunctorOps, toTraverseOps}
import com.jcube.quickbooks.model.Config
import com.jcube.quickbooks.model.online.Payment.PaymentId
import com.jcube.quickbooks.model.online.{Payment, PaymentResponse, SlimPayment}
import io.circe.{Decoder, Encoder}

trait PaymentService[F[_]] {
  def get(id: PaymentId): F[PaymentResponse]

  def update(updatedPayment: Payment): F[Unit]

  // todo should this be best-effort instead of giving up on the first error?
  def update(lines: List[SlimPayment]): F[Unit]
}

object PaymentService {
  def apply[F[_] : Async](cfg: Config)(implicit decoder: Decoder[PaymentResponse],
                                       encoder: Encoder[Payment]): PaymentService[F] = new RestService[F] with PaymentService[F] {
    override protected def config: Config = cfg

    override def get(id: PaymentId): F[PaymentResponse] = get(cfg.paymentUrl.addPath(id.value))

    override def update(updatedPayment: Payment): F[Unit] = post[Payment](updatedPayment, cfg.paymentUrl)

    override def update(lines: List[SlimPayment]): F[Unit] = {
      lines.traverse { case SlimPayment(paymentId, paymentLine) =>
        get(paymentId).flatMap { existingPaymentResponse =>
          val updatedPayment = existingPaymentResponse.Payment.copy(Line = existingPaymentResponse.Payment.Line :+ paymentLine)
          update(updatedPayment)
        }
      }.map(_.void)
    }
  }
}
