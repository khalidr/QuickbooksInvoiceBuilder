package com.jcube.quickbooks.services

import cats.effect.kernel.Async
import cats.implicits.{catsSyntaxApplicativeId, catsSyntaxOptionId, toFlatMapOps, toFunctorOps, toTraverseOps}
import com.jcube.quickbooks.model.Config
import com.jcube.quickbooks.model.online.Invoice.DocNumber
import com.jcube.quickbooks.model.online.{BatchItem, BatchItemRequest, Invoice, InvoiceItem}
import io.circe.{Json, JsonObject}
import io.circe.syntax._

trait BatchItemsService[F[_]] {
  def deleteInvoices(docNums: List[DocNumber]): F[Json]
}

object BatchItemsService {
  def apply[F[_] : Async](cfg: Config, invoiceService: InvoiceService[F]): BatchItemsService[F] =
    new RestService[F] with BatchItemsService[F] {
      override protected def config: Config = cfg

      override def deleteInvoices(docNums: List[DocNumber]): F[Json] =
        for {
          invoices <- docNums.traverse {
            invoiceService.getByDocNumber
          }.map(_.flatten)
          maybeRequest = buildBulkRequest(invoices)
          _ = println(maybeRequest.get.asJson.spaces2)
          response <- maybeRequest.map {
            post[BatchItemRequest, Json](_, config.batchItemUrl)
          }.getOrElse(Json.fromJsonObject(JsonObject.empty).pure)
        } yield response
    }

  private def buildBulkRequest(invoices: List[Invoice]): Option[BatchItemRequest] = {
    val items = for {
      (invoice, idx) <- invoices.zipWithIndex
      id <- invoice.Id
      syncToken <- invoice.SyncToken
    } yield
      BatchItem(
        idx.toString, "delete", InvoiceItem(id, syncToken)
      )

    if (items.nonEmpty) BatchItemRequest(items).some else None
  }

}
