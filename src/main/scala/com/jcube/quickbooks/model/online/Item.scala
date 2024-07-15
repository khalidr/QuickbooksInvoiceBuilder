package com.jcube.quickbooks.model.online

import io.estatico.newtype.macros.newtype

case class Item(
                 FullyQualifiedName: String,
                 //domain: String,
                 Name: String,
                 Active: Option[Boolean],
                 Type: String,
                 Id: String,
                // MetaData: MetaData
               )

case class ItemRecord(Item: Item, time: String)

object ItemRecord {
  @newtype case class ItemId(value: String)
}
