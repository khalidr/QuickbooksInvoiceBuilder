package com.jcube.quickbooks

import cats.implicits.catsSyntaxEitherId
import enumeratum.{Enum, EnumEntry}
import io.circe.{Decoder, HCursor}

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
}
