
package com.jcube.quickbooks.services

import cats.{Applicative, Parallel}
import cats.effect.kernel.Async
import cats.implicits.{catsSyntaxApplicativeError, catsSyntaxApplicativeErrorId, catsSyntaxApplicativeId, catsSyntaxFlatMapOps, catsSyntaxOptionId, toFlatMapOps, toFunctorOps}
import com.github.blemale.scaffeine.{Cache, Scaffeine}
import com.jcube.quickbooks.model.online.Invoice.{DocNumber, InvoiceId}
import com.jcube.quickbooks.model.online.{DeleteInvoiceRequest, DeleteInvoiceResponse, DeleteStatus, DeletedInvoiceResponseDetails, Invoice, InvoiceQueryResponse, InvoiceResponse}
import com.jcube.quickbooks.model.{Config, GeneralError}
import com.jcube.quickbooks.syntax.traversableSyntax
import io.circe.{Decoder, Encoder}
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger

//see https://developer.intuit.com/app/developer/qbo/docs/workflows/create-an-invoice
trait InvoiceService[F[_]] {
  def create(invoice: Invoice): F[InvoiceId]

  def get(invoiceId: InvoiceId): F[InvoiceResponse]

  def getByDocNumber(docNumber: DocNumber): F[Option[Invoice]]

  def delete(invoice: Invoice): F[Unit]

  def fetchInvoicesByDoc(docNumbers: List[DocNumber], invoiceService: InvoiceService[F], csvErrorLogFn: (DocNumber, Throwable) => F[Unit]): F[List[Invoices]]
}

object InvoiceService {
  def apply[F[_] : Async: Parallel](cfg: Config)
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

      /**
       *
       * Fetch both restored and invoice to delete
       */
      def fetchInvoicesByDoc(docNumbers: List[DocNumber], invoiceService: InvoiceService[F], csvErrorLogFn: (DocNumber, Throwable) => F[Unit]): F[List[Invoices]] = {
        def fetch(restoredDocNumber: DocNumber) = {
          val docNumberToDelete = restoredDocNumber.withoutMarker
          for {
            maybeRestored <- invoiceService.getByDocNumber(restoredDocNumber)
            maybeToDelete <- invoiceService.getByDocNumber(docNumberToDelete)
            restored <- maybeRestored.map(_.pure).getOrElse(GeneralError(s"Invoice with docNumber ${restoredDocNumber.value} was not found").raiseError)
            toDelete <- maybeToDelete.map(_.pure).getOrElse(GeneralError(s"Invoice with docNumber ${docNumberToDelete.value} was not found").raiseError)
          } yield Invoices(restored = restored, toDelete = toDelete)
        }

        docNumbers.safeParTraverse(3) { restoredDocNum =>
          fetch(restoredDocNum).map(_.some)
            .recoverWith {
              case err => logger.warn(err)(s"Error getting fetching invoices by docNum $restoredDocNum") >> csvErrorLogFn(restoredDocNum, err) >> Option.empty[Invoices].pure
            }
        }.map(_.flatten)
      }
    }
}

case class Invoices(restored: Invoice, toDelete: Invoice)

