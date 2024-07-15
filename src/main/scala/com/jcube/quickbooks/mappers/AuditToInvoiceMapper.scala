package com.jcube.quickbooks.mappers

import cats.implicits.{catsSyntaxApplicativeErrorId, catsSyntaxOptionId, toFlatMapOps, toFunctorOps}
import com.jcube.quickbooks.ErrorF
import com.jcube.quickbooks.model.Account.AccountId
import com.jcube.quickbooks.model.audit.DetailType.TAX
import com.jcube.quickbooks.model.audit.TransactionLineType.PRODUCT
import com.jcube.quickbooks.model.audit.{AuditRecord, Line}
import com.jcube.quickbooks.model.online.ItemRecord.ItemId
import com.jcube.quickbooks.model.online.{DetailType, Invoice, ItemAccountRef, ItemRecord, ItemRef, SalesItemLineDetail, Line => InvoiceLine}
import com.jcube.quickbooks.model.{AccountRecord, EmptyId, MappingError, UnknownDetailType}
import com.jcube.quickbooks.services.{AccountService, ItemService}
import com.typesafe.scalalogging.LazyLogging


class AuditToInvoiceMapper[F[_] : ErrorF](accountService: AccountService[F], itemService: ItemService[F]) extends LazyLogging {

  def map(auditRecord: AuditRecord): F[Invoice] = {
    val entity = auditRecord.what.entity
    val transaction = entity.TRANSACTION

    for {
      auditLine <- transaction.lines
    } yield
    Invoice{

    }
  }

  def mapLine(auditLine: Line, transactionId: String): F[InvoiceLine] = {

    def buildInvoiceLineFromProduct: F[InvoiceLine] = for {
      account <- auditLine.accountId.map(accountId => accountService.get(AccountId(accountId))).getOrElse(EmptyId("AccountId", auditLine.id).raiseError)
      item <- auditLine.productId.map(id => itemService.get(ItemId(id))).getOrElse(EmptyId("ItemId", auditLine.id).raiseError)
    } yield
      InvoiceLine(
        detailType = DetailType.SalesItemLineDetail,
        amount = auditLine.userEnteredHomeAmount,
        lineNum = auditLine.lineOrder.some,
        salesItemLineDetail = buildSalesLineDetail(auditLine, account, item),
        description = auditLine.description
      )

    def buildInvoiceLineFromTax: F[InvoiceLine] = ???


    auditLine.`type` match {
      case Some(PRODUCT) => buildInvoiceLineFromProduct
      case _ =>
        auditLine.detailType match {
          case Some(TAX) => buildInvoiceLineFromTax
          case Some(other) => UnknownDetailType(other).raiseError
          case _ => MappingError(s"Could not map line ${auditLine.lineOrder} for transaction $transactionId").raiseError
        }
    }
  }

  private[mappers] def buildSalesLineDetail(line: Line, accountRecord: AccountRecord, itemRecord: ItemRecord): SalesItemLineDetail = {
    SalesItemLineDetail(
      itemRef = ItemRef(
        name = itemRecord.Item.FullyQualifiedName,
        value = itemRecord.Item.Id
      ).some,
      unitPrice = line.quantity.map(line.userEnteredAmount / _),
      qty = line.quantity,
      itemAccountRef = ItemAccountRef(
        name = accountRecord.Account.Id,
        value = accountRecord.Account.FullyQualifiedName
      ).some,
      taxCodeRef = None,
      taxClassificationRef = None
    )
  }

}
