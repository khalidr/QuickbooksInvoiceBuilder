
package com.jcube.quickbooks.services

import cats.Applicative
import cats.effect.kernel.Async
import cats.implicits.{catsSyntaxApplicativeErrorId, catsSyntaxApplicativeId, catsSyntaxFlatMapOps, toFlatMapOps, toFunctorOps}
import com.github.blemale.scaffeine.{Cache, Scaffeine}
import com.jcube.quickbooks.model.online.Invoice.{DocNumber, InvoiceId}
import com.jcube.quickbooks.model.online.{DeleteInvoiceRequest, DeleteInvoiceResponse, DeleteStatus, DeletedInvoiceResponseDetails, Invoice, InvoiceQueryResponse, InvoiceResponse}
import com.jcube.quickbooks.model.{Config, GeneralError}
import io.circe.{Decoder, Encoder}
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger

//see https://developer.intuit.com/app/developer/qbo/docs/workflows/create-an-invoice
trait InvoiceService[F[_]] {
  def create(invoice: Invoice): F[InvoiceId]

  def get(invoiceId: InvoiceId): F[InvoiceResponse]

  def getByDocNumber(docNumber: DocNumber): F[Option[Invoice]]

  def delete(invoice: Invoice): F[Unit]
}

object InvoiceService {
  def apply[F[_] : Async](cfg: Config)
                         (implicit encoder: Encoder[Invoice], decoder: Decoder[InvoiceResponse]): InvoiceService[F] =
    new RestService[F] with InvoiceService[F] {
      implicit val logger: Logger[F] = Slf4jLogger.getLogger[F]

      implicit private val cache: Cache[InvoiceId, InvoiceResponse] = Scaffeine().build[InvoiceId, InvoiceResponse]()

      override protected def config: Config = cfg

      override def create(invoice: Invoice): F[InvoiceId] = {
        logger.debug(s"Creating invoice ${invoice.DocNumber}: " + encoder.apply(invoice).noSpaces) >>
          post[Invoice, InvoiceResponse](invoice, cfg.invoiceUrl)(Invoice.encoder, InvoiceResponse.decoder).flatMap {
            _.Invoice.Id.map(_.pure).getOrElse(GeneralError(s"Invoice Id was empty. $invoice").raiseError)
          }
      }

      override def get(invoiceId: InvoiceId): F[InvoiceResponse] = get(cfg.invoiceUrl.addPath(invoiceId.value))

      override def getByDocNumber(docNumber: DocNumber): F[Option[Invoice]] = {
        val url = config.queryUrl.withParams("query" -> s"select * from Invoice where DocNumber = '${docNumber.value}'")
        get[InvoiceQueryResponse](url).map(_.QueryResponse.flatMap(_.Invoice.flatMap(_.headOption)))
      }

      override def delete(invoice: Invoice): F[Unit] = {
        val url = config.invoiceUrl.addParams("operation" -> "delete")

        {
          for {
            invoiceId <- invoice.Id
            syncToken <- invoice.SyncToken
          } yield {
            post[DeleteInvoiceRequest, DeleteInvoiceResponse](DeleteInvoiceRequest(invoiceId, syncToken), url)
              .flatMap { case DeleteInvoiceResponse(DeletedInvoiceResponseDetails(status, _), _) =>

                status match {
                  case DeleteStatus.Deleted => Applicative[F].unit
                  case DeleteStatus.Other(str) => GeneralError(s"Invoice with id ${invoiceId.value} and syncToken $syncToken was not deleted: $str").raiseError[F, Unit]
                }
              }
          }
        }.getOrElse(().pure)
      }
    }
}

