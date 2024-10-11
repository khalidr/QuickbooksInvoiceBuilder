package com.jcube.quickbooks.model.online

import com.jcube.quickbooks.model.TaxRateId
import io.circe.{Decoder, Encoder}
import io.circe.generic.semiauto.{deriveDecoder, deriveEncoder}

case class TaxRateRef(value: TaxRateId, name: Option[String])

object TaxRateRef {
  implicit val encoder: Encoder[TaxRateRef] = deriveEncoder
  implicit val decoder: Decoder[TaxRateRef] = deriveDecoder
}
