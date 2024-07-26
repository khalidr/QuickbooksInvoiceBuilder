
package com.jcube.quickbooks.services

import cats.effect.kernel.Async
import cats.implicits.{catsSyntaxApplicativeErrorId, catsSyntaxApplicativeId, toFlatMapOps}
import com.jcube.quickbooks.model.online.Invoice
import com.jcube.quickbooks.model.online.Invoice.InvoiceId
import com.jcube.quickbooks.model.{Config, GeneralError}
import io.circe.{Decoder, Encoder}

//see https://developer.intuit.com/app/developer/qbo/docs/workflows/create-an-invoice
trait InvoiceService[F[_]] {
  def create(invoice: Invoice): F[InvoiceId]
}

object InvoiceService {
  def apply[F[_] : Async](cfg: Config)
                         (implicit encoder: Encoder[Invoice], decoder: Decoder[Invoice]): InvoiceService[F] =
    new RestService[F] with InvoiceService[F] {
      //implicit val logger: Logger[F] = Slf4jLogger.getLogger[F]

      override protected def config: Config = cfg

      override def create(invoice: Invoice): F[InvoiceId] = {
        val withUpdatedDocNumber = invoice.copy(DocNumber = invoice.DocNumber.appendedAll("_KREID_TEST"))
        println("************ invoice json")
        println(encoder.apply(invoice).spaces2)

        post[Invoice, Invoice](withUpdatedDocNumber, cfg.invoiceUrl).flatMap {
          _.Id.map(_.pure).getOrElse(GeneralError(s"Invoice Id was empty. $invoice").raiseError)
        }
      }
    }
}

