package com.jcube.quickbooks.mappers

import cats.implicits.{catsSyntaxApplicativeErrorId, catsSyntaxOptionId, toFlatMapOps, toFunctorOps, toTraverseOps}
import com.jcube.quickbooks.ErrorF
import com.jcube.quickbooks.model.Account.AccountId
import com.jcube.quickbooks.model.audit.DetailType.TAX
import com.jcube.quickbooks.model.audit.TransactionLineType.PRODUCT
import com.jcube.quickbooks.model.audit.{AuditRecord, Line}
import com.jcube.quickbooks.model.online.ItemRecord.ItemId
import com.jcube.quickbooks.model.online.{CustomerRef, DetailType, Invoice, ItemAccountRef, ItemRecord, ItemRef, SalesItemLineDetail, Line => InvoiceLine}
import com.jcube.quickbooks.model.{AccountRecord, EmptyId, MappingError, UnknownDetailType}
import com.jcube.quickbooks.services.{AccountService, ItemService}
import com.typesafe.scalalogging.LazyLogging


class AuditToInvoiceMapper[F[_] : ErrorF](accountService: AccountService[F], itemService: ItemService[F]) extends LazyLogging {

  def map(auditRecord: AuditRecord): F[Invoice] = {
    val entity = auditRecord.what.entity
    val transaction = entity.TRANSACTION

    // todo potential optimization using parallel threads
    val linesF = for {
      auditLine <- transaction.lines
    } yield
      mapLine(auditLine, transaction.id)

    linesF.sequence.map { lines =>
      Invoice(
        DocNumber = transaction.referenceNumber,
        LinkedTxn = List.empty, //todo this may need to be set using the UPDATE api
        Line = lines,
        CustomerRef =
          CustomerRef(
            name = entity.TX_NAME,
            value = transaction.contactId
          )
      )
    }
  }

  def mapLine(auditLine: Line, transactionId: String): F[InvoiceLine] = {

    def buildInvoiceLineFromProduct: F[InvoiceLine] = for {
      account <- auditLine.accountId.map(accountId => accountService.get(AccountId(accountId))).getOrElse(EmptyId("AccountId", auditLine.id).raiseError)
      item <- auditLine.productId.map(id => itemService.get(ItemId(id))).getOrElse(EmptyId("ItemId", auditLine.id).raiseError)
    } yield
      InvoiceLine(
        DetailType = DetailType.SalesItemLineDetail,
        Amount = auditLine.userEnteredHomeAmount,
        LineNum = auditLine.lineOrder.some,
        SalesItemLineDetail = buildSalesLineDetail(auditLine, account, item),
        Description = auditLine.description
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
      ItemRef = ItemRef(
        name = itemRecord.Item.FullyQualifiedName,
        value = itemRecord.Item.Id
      ).some,
      UnitPrice = line.quantity.map(line.userEnteredAmount / _),
      Qty = line.quantity,
      ItemAccountRef = ItemAccountRef(
        name = accountRecord.Account.Id,
        value = accountRecord.Account.FullyQualifiedName
      ).some,
      TaxCodeRef = None,
      TaxClassificationRef = None
    )
  }

}
