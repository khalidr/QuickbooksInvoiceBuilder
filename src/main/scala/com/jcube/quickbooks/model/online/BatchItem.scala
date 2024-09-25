package com.jcube.quickbooks.model.online

import com.jcube.quickbooks.model.online.Invoice.InvoiceId
import io.circe.generic.semiauto.{deriveDecoder, deriveEncoder}
import io.circe.{Decoder, Encoder}


case class BatchItem(bId: String, operation: String, Invoice: InvoiceItem)

case class InvoiceItem(Id: InvoiceId, SyncToken: String)

object InvoiceItem {
  implicit val encoder: Encoder[InvoiceItem] = deriveEncoder
  implicit val decoder: Decoder[InvoiceItem] = deriveDecoder
}

object BatchItem {
  implicit val encoder: Encoder[BatchItem] = deriveEncoder
  implicit val decoder: Decoder[BatchItem] = deriveDecoder
}


case class BatchItemRequest(BatchItemRequest: List[BatchItem])

object BatchItemRequest {
  implicit val encoder: Encoder[BatchItemRequest] = deriveEncoder
  implicit val decoder: Decoder[BatchItemRequest] = deriveDecoder
}
