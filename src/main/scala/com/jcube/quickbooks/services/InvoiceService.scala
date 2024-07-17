
package com.jcube.quickbooks.services

import cats.effect.kernel.Async
import com.jcube.quickbooks.model.Config
import com.jcube.quickbooks.model.online.Invoice
import io.circe.{Decoder, Encoder}

trait InvoiceService[F[_]] {
  def create(invoice: Invoice): F[Unit]
}

object InvoiceService {
  def apply[F[_] : Async](cfg: Config)
                         (implicit decoder: Decoder[Invoice],
                          encoder: Encoder[Invoice]): InvoiceService[F] =
    new BaseRestService[F] with InvoiceService[F] {
      override protected def config: Config = cfg

      override def create(invoice: Invoice): F[Unit] = post(invoice, cfg.invoiceUrl)
    }
}

