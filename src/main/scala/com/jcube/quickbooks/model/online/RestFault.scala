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

