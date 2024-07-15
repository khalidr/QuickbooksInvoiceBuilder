package com.jcube.quickbooks.model

import com.jcube.quickbooks.model.audit.DetailType

import scala.util.control.NoStackTrace

sealed trait AppError extends Throwable {
  def message: Option[String] = None
}

case class MappingError(msg: String) extends AppError {
  override val message: Option[String] = Some(msg)
}

case class ItemNotFound(id: String) extends AppError {
  override val message: Option[String] = Some(s"Item with Id $id not found")
}

case class AccountNotFount(id: String) extends AppError {
  override val message: Option[String] = Some(s"Account with Id $id not found")
}

case class EmptyId(kind: String, auditRecordId: String) extends AppError {
  override val message: Option[String] = Some(s"$kind Id for auditRecord $auditRecordId was empty")
}

case class UnknownDetailType(tpe: DetailType) extends AppError



case class RestClientError(msg: String) extends AppError {
  override def message: Option[String] = Some(msg)
}

case class LoadError(msg: String) extends AppError {
  override def message: Option[String] = Some(msg)
}
