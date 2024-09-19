package com.jcube.quickbooks.model

import cats.data.NonEmptyList
import cats.implicits.{catsSyntaxOptionId, none}
import com.jcube.quickbooks.model.online.FaultError
import sttp.model.{StatusCode, Uri}

import java.time.ZonedDateTime
import scala.util.control.NoStackTrace

sealed abstract class AppError(message: Option[String], cause: Option[Throwable]) extends Throwable(message.getOrElse(""), cause.getOrElse(new NoStackTrace {}))

case class MappingError(msg: String) extends AppError(Some(msg), None)
//
//case class ItemNotFound(id: String) extends AppError(Some(s"Item with Id $id not found"))
//
//case class AccountNotFound(id: String) extends AppError(Some(s"Account with Id $id not found"))

case class AppErrors(errors: NonEmptyList[AppError]) extends Throwable(errors.map(_.getMessage).toList.mkString(": "))

case class EmptyId(kind: String, auditRecordId: Option[String])
  extends AppError(Some(s"Id for $kind was empty. ${auditRecordId.map(id => s"auditRecord transactionId = $id").getOrElse("")} "), None)

case class GeneralError(msg: String) extends AppError(msg.some, none)

case class EntityNotFound(kind: String, id: String) extends AppError(Some(s"'$kind' Id with value $id was not found'"), None)

case class RestClientError(url: Uri, msg: String, cause: Option[Throwable]) extends AppError(Some(msg), cause)

case class LoadError(msg: String) extends AppError(Some(msg), none)

case class CsvParseError(msg: String) extends AppError(Some(msg), None)

case class IntuitResponseError(url: Uri, status: StatusCode, errors: String, time: Option[ZonedDateTime], requestBody: Option[String], cause: Option[Throwable])
  extends AppError(s"url: $url status: $status ${time.map(t => s"time: $t").getOrElse("")} ${requestBody.map(b => s"request Body: $b").getOrElse("")} errors: $errors".some, cause)

object IntuitResponseError {
  def apply(url: Uri, status: StatusCode, errors: List[FaultError], time: Option[ZonedDateTime], requestBody: Option[String], cause: Option[Throwable]): IntuitResponseError =
    IntuitResponseError(url, status, errors.mkString(": "), time, requestBody, cause)
}
