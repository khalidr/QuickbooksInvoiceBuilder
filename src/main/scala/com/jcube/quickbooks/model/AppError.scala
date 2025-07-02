package com.jcube.quickbooks.model

import cats.data.NonEmptyList
import cats.implicits.{catsSyntaxOptionId, none}
import com.jcube.quickbooks.model.online.FaultError
import sttp.model.{StatusCode, Uri}

import java.time.ZonedDateTime
import scala.util.control.NoStackTrace

sealed abstract class AppError(message: Option[String], cause: Option[Throwable]) extends Throwable(message.getOrElse(""), cause.getOrElse(new NoStackTrace {}))

case class MappingError(msg: String) extends AppError(Some(msg), None)

case class EmptyValue(kind: String, auditRecordId: Option[String])
  extends AppError(Some(s"Id for $kind was empty. ${auditRecordId.map(id => s"auditRecord transactionId = $id").getOrElse("")} "), None)

case class GeneralError(msg: String) extends AppError(msg.some, none)

case class RestClientError(url: Uri, msg: String, cause: Option[Throwable], status: StatusCode) extends AppError(Some(s"url: $url status: $status $msg"), cause)

case class LoadError(msg: String, cause: Option[Throwable] = None) extends AppError(Some(msg), cause)

case class CsvParseError(msg: String) extends AppError(Some(msg), None)

case class IntuitResponseError(url: Uri, status: StatusCode, errors: String, time: Option[ZonedDateTime], requestBody: Option[String], cause: Option[Throwable], response: Option[String])
  extends AppError(s"url: $url status: $status ${time.map(t => s"time: $t").getOrElse("")} ${requestBody.map(b => s"request Body: $b").getOrElse("")} errors: $errors".some, cause)

object IntuitResponseError {
  def apply(url: Uri, status: StatusCode, errors: List[FaultError], time: Option[ZonedDateTime], requestBody: Option[String], cause: Option[Throwable], response: Option[String]): IntuitResponseError =
    IntuitResponseError(url, status, errors.mkString(": "), time, requestBody, cause, response)
}
