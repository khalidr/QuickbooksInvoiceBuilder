package com.jcube.quickbooks.model.online

import com.jcube.quickbooks.model.online.Item.ItemId
import io.circe.generic.semiauto.{deriveDecoder, deriveEncoder}
import io.circe.{Decoder, Encoder, Json}
import io.estatico.newtype.macros.newtype

case class IncomeAccountRef(value: String, name: String)

object IncomeAccountRef {
  implicit val encoder: Encoder[IncomeAccountRef] = deriveEncoder
  implicit val decoder: Decoder[IncomeAccountRef] = deriveDecoder
}

case class ExpenseAccountRef(value: String, name: String)

object ExpenseAccountRef {
  implicit val encoder: Encoder[ExpenseAccountRef] = deriveEncoder
  implicit val decoder: Decoder[ExpenseAccountRef] = deriveDecoder
}

case class Item(
                 Name: String,
                 Description: Option[String],
                 Active: Boolean,
                 FullyQualifiedName: String,
//                 Taxable: Boolean,
//                 UnitPrice: Double,
//                 Type: Option[String],
                 IncomeAccountRef: Option[IncomeAccountRef],
//                 PurchaseDesc: Option[String],
//                 PurchaseCost: Double,
                ExpenseAccountRef: Option[ExpenseAccountRef],
//                 TrackQtyOnHand: Boolean,
//                 DeferredRevenue: Option[Boolean],
//                 domain: String,
                 sparse: Boolean,
                 Id: ItemId,
                 SyncToken: String
               )

object Item {
  implicit val encoder: Encoder[Item] = deriveEncoder
  implicit val decoder: Decoder[Item] = deriveDecoder

  @newtype case class ItemId(value: String)

  object ItemId {
    implicit val encoder: Decoder[ItemId] = Decoder.instance{_.as[String].map(ItemId.apply)}
    implicit val decoder: Encoder[ItemId] = (a: ItemId) => Json.fromString(a.value)
  }
}

case class ItemResponse(Item: Item, time: String)

object ItemResponse {
  implicit val encoder: Encoder[ItemResponse] = deriveEncoder
  implicit val decoder: Decoder[ItemResponse] = deriveDecoder
}

case class ItemsResponse(QueryResponse: ItemsResponse.QueryResponse)

object ItemsResponse {
  case class QueryResponse(Item: List[Item])

  implicit val qrEncoder: Encoder[QueryResponse] = deriveEncoder
  implicit val qrDecoder: Decoder[QueryResponse] =
    Decoder.instance { cursor =>
      for {
        items <- cursor.downField("Item").as[Option[List[Item]]]
      } yield QueryResponse(items.toList.flatten)
    }

  implicit val encoder: Encoder[ItemsResponse] = deriveEncoder
  implicit val decoder: Decoder[ItemsResponse] = deriveDecoder


}



