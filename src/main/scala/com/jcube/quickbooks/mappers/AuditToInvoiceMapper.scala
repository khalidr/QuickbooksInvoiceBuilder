package com.jcube.quickbooks.mappers

import cats.implicits.{catsSyntaxApplicativeError, catsSyntaxApplicativeErrorId, catsSyntaxApplicativeId, catsSyntaxOptionId, toFlatMapOps, toFunctorOps, toTraverseOps}
import com.jcube.quickbooks.ErrorF
import com.jcube.quickbooks.model.Account.AccountId
import com.jcube.quickbooks.model.audit.DetailType.TAX
import com.jcube.quickbooks.model.audit.TransactionLineType.PRODUCT
import com.jcube.quickbooks.model.audit.{AuditRecord, Line}
import com.jcube.quickbooks.model.online.ItemRecord.ItemId
import com.jcube.quickbooks.model.online.{CustomerRef, DetailType, Invoice, ItemAccountRef, ItemRecord, ItemRef, SalesItemLineDetail, TaxLine, TaxLineDetail, TaxRateRef, TxnTaxDetail, Line => InvoiceLine}
import com.jcube.quickbooks.model.{AccountRecord, EmptyId}
import com.jcube.quickbooks.services.{AccountService, ItemService}
import com.typesafe.scalalogging.LazyLogging


class AuditToInvoiceMapper[F[_] : ErrorF](accountService: AccountService[F], itemService: ItemService[F]) extends LazyLogging {

  def map(auditRecord: AuditRecord): F[Invoice] = {
    val entity = auditRecord.what.entity
    val transaction = entity.TRANSACTION

    val taxAuditLines = transaction.lines.filter(_.detailType.contains(TAX))
    val productAuditLines = transaction.lines.filter(_.`type`.contains(PRODUCT))

    // todo potential optimization using parallel threads
    val invoiceItemLinesF = productAuditLines.map(buildInvoiceLine).sequence
    val taxLinesF = taxAuditLines.map(buildInvoiceLineFromTax(_, transaction.id)).sequence

    for {
      invoiceLines <- invoiceItemLinesF
      taxLines <- taxLinesF
    } yield
      Invoice(
        DocNumber = transaction.referenceNumber,
        LinkedTxn = List.empty, //todo this may need to be set using the UPDATE api
        Line = invoiceLines,
        CustomerRef =
          CustomerRef(
            name = entity.TX_NAME,
            value = transaction.contactId
          ),
        TxnTaxDetail = TxnTaxDetail(
          TaxLine = taxLines
        )
      )
  }

  private[mappers] def buildInvoiceLine(auditLine: Line): F[InvoiceLine] = for {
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

  private[mappers] def buildInvoiceLineFromTax(auditLine: Line, transactionId: String): F[TaxLine] =
    auditLine.taxRateId.map { rateId =>
      TaxLine(
        TaxLineDetail = TaxLineDetail(
          TaxRateRef = TaxRateRef(rateId)
        )
      ).pure
    }.getOrElse(EmptyId("taxRateId", transactionId))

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
