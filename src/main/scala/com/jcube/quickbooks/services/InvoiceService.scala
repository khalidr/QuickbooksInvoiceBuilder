
package com.jcube.quickbooks.services

import cats.effect.kernel.Async
import cats.implicits.catsSyntaxApplicativeId
import com.jcube.quickbooks.model.Config
import com.jcube.quickbooks.model.online.Invoice
import io.circe.{Decoder, Encoder, Json}

//see https://developer.intuit.com/app/developer/qbo/docs/workflows/create-an-invoice
trait InvoiceService[F[_]] {
  def create(invoice: Invoice)(implicit encoder: Encoder[Invoice]): F[Unit]
}

object InvoiceService {
  def apply[F[_] : Async](cfg: Config): InvoiceService[F] =
    new RestService[F] with InvoiceService[F] {
      //implicit val logger: Logger[F] = Slf4jLogger.getLogger[F]

      override protected def config: Config = cfg

      override def create(invoice: Invoice)(implicit encoder: Encoder[Invoice]): F[Unit] = {
        val withUpdatedDocNumber = invoice.copy(DocNumber = invoice.DocNumber.appendedAll("_KREID_TEST"))
        println("************ invoice json")
        println(encoder.apply(invoice).spaces2)
        ().pure
        //post[Invoice](withUpdatedDocNumber, cfg.invoiceUrl)
      }
    }
}

