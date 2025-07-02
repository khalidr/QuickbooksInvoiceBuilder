package com.jcube.quickbooks.model.online

import io.circe.{Decoder, Encoder}
import io.circe.generic.semiauto.{deriveDecoder, deriveEncoder}

import java.time.ZonedDateTime

case class MetaData(
                     CreateTime: ZonedDateTime,
                     LastModifiedByRef: Option[LastModifiedByRef] = None,
                     LastUpdatedTime: ZonedDateTime
                   )

object MetaData {
  implicit val metaDataEncoder: Encoder[MetaData] = deriveEncoder[MetaData].mapJson(_.dropNullValues)
  implicit val metaDataDecoder: Decoder[MetaData] = deriveDecoder
  implicit val lastModifiedByRefEncoder: Encoder[LastModifiedByRef] = deriveEncoder[LastModifiedByRef].mapJson(_.dropNullValues)
  implicit val lastModifiedByRefDecoder: Decoder[LastModifiedByRef] = deriveDecoder
}

case class LastModifiedByRef(value: String)
