package com.jcube.quickbooks

import cats.implicits.catsSyntaxEitherId
import enumeratum.{Enum, EnumEntry}
import io.circe.syntax.EncoderOps
import io.circe.{Decoder, Encoder, HCursor, Json}
import io.estatico.newtype.macros.newtype

package object model {

  def safeEnumCirceDecoder[A <: EnumEntry, B <: Enum[A]](enumEntry: B, otherEntryFn: String => A): Decoder[A] =
    (c: HCursor) => {
      val value1 = c.as[String]
      value1.flatMap { str =>
        enumEntry.withNameOption(str) match {
          case Some(value) => value.asRight
          case None => otherEntryFn(str).asRight
        }
      }
    }

  @newtype case class TaxCodeId(value: String)

  object TaxCodeId {
    implicit val decoder: Decoder[TaxCodeId] = (c: HCursor) =>
      c.as[Int].map(id => TaxCodeId(id.toString))
        .orElse(c.as[String].map(TaxCodeId.apply))

    implicit val encoder: Encoder[TaxCodeId] = (a: TaxCodeId) => Json.fromString(a.value)

  }

  @newtype case class TaxRateId(value: String)

  object TaxRateId {
    implicit val encoder: Encoder[TaxRateId] = Encoder.instance {
      _.value.asJson
    }
    implicit val decoder: Decoder[TaxRateId] = (c: HCursor) =>
      c.as[Int].map(r => TaxRateId(r.toString))
        .orElse(c.as[String].map(TaxRateId.apply))
  }
}
