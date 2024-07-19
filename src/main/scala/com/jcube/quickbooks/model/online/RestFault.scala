package com.jcube.quickbooks.model.online

import cats.syntax.either._

import java.time.ZonedDateTime

// Intuit response object upon failure

case class IntuitErrorResponse(Fault: RestFault, time: Option[ZonedDateTime])

case class RestFault(
                      Error: List[FaultError],
                      `type`: String
                    )

case class FaultError(Message: Option[String], Detail: Option[String], code: Option[String], Element: Option[String])

/*
object IntuitErrorResponse {
  def apply[F[_] : MonadThrow](xmlStr: String): F[IntuitErrorResponse] = {

    def faultList(xml: Seq[Node]): List[FaultError] = {

    }

    def fromXml(xml: Elem): IntuitErrorResponse = {
      for {
        time <- xml \ "time"
        tpe <- xml \ "Fault" \ "@type"
        faultListXml <- xml \ "Fault"
      } yield {
        val faultList =  faultListXml.child
      }
    }

    for {
      xml <- MonadThrow[F].catchNonFatal(XML.loadString(xmlStr))

    } yield ???
  }
}
*/
