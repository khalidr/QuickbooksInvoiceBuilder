package com.jcube.quickbooks.model.online

case class Item(
                 FullyQualifiedName: String,
                 domain: String,
                 Name: String,
                 SyncToken: String,
                 sparse: Boolean,
                 Active: Boolean,
                 Type: String,
                 Id: String,
                 MetaData: MetaData
               )

case class Root(Item: Item, time: String)