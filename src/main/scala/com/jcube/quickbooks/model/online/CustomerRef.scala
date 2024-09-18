package com.jcube.quickbooks.model.online

import io.circe.{Decoder, Encoder}
import io.circe.generic.semiauto.{deriveDecoder, deriveEncoder}

case class CustomerRef(
                        value: String,
                        name: Option[String]
                      )

object  CustomerRef {

  implicit val encoder: Encoder[CustomerRef] = deriveEncoder
  implicit val decoder: Decoder[CustomerRef] = deriveDecoder
  def forId(id: String): CustomerRef  = CustomerRef(id, None)
}
