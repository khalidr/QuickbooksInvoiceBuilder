
package com.jcube.quickbooks.services

import cats.effect.kernel.Async
import cats.implicits.{catsSyntaxApplicativeErrorId, catsSyntaxApplicativeId, catsSyntaxFlatMapOps, toFlatMapOps}
import com.jcube.quickbooks.model.online.{Invoice, InvoiceResponse}
import com.jcube.quickbooks.model.online.Invoice.{DocNumber, InvoiceId}
import com.jcube.quickbooks.model.{Config, GeneralError}
import io.circe.{Decoder, Encoder}
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger

//see https://developer.intuit.com/app/developer/qbo/docs/workflows/create-an-invoice
trait InvoiceService[F[_]] {
  def create(invoice: Invoice): F[InvoiceId]

  def get(invoiceId: InvoiceId): F[InvoiceResponse]
}

object InvoiceService {
  def apply[F[_] : Async](cfg: Config)
                         (implicit encoder: Encoder[Invoice], decoder: Decoder[InvoiceResponse]): InvoiceService[F] =
    new RestService[F] with InvoiceService[F] {
      implicit val logger: Logger[F] = Slf4jLogger.getLogger[F]

      override protected def config: Config = cfg

      override def create(invoice: Invoice): F[InvoiceId] = {
        val withUpdatedDocNumber = invoice.copy(DocNumber = DocNumber(invoice.DocNumber.value.prependedAll("R:")))

        logger.debug(s"Creating invoice ${withUpdatedDocNumber.DocNumber}: " + encoder.apply(invoice).noSpaces) >>
          post[Invoice, InvoiceResponse](withUpdatedDocNumber, cfg.invoiceUrl)(Invoice.encoder, InvoiceResponse.decoder).flatMap {
            _.Invoice.Id.map(_.pure).getOrElse(GeneralError(s"Invoice Id was empty. $invoice").raiseError)
          }
      }

      override def get(invoiceId: InvoiceId): F[InvoiceResponse] = get(cfg.invoiceUrl.addPath(invoiceId.value))
    }
}

