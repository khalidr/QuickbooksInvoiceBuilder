package com.jcube.quickbooks.mappers

import cats.MonadThrow
import cats.implicits.{catsSyntaxApplicativeErrorId, catsSyntaxApplicativeId, catsSyntaxOptionId, toFlatMapOps, toFunctorOps, toTraverseOps}
import com.jcube.quickbooks.model.Account.AccountId
import com.jcube.quickbooks.model.audit.DetailType.TAX
import com.jcube.quickbooks.model.audit.TransactionLineType.PRODUCT
import com.jcube.quickbooks.model.audit.{AuditRecord, Line}
import com.jcube.quickbooks.model.online.ItemResponse.ItemId
import com.jcube.quickbooks.model.online.{CustomerRef, DetailType, Invoice, ItemAccountRef, ItemRef, ItemResponse, SalesItemLineDetail, TaxLine, TaxLineDetail, TaxRateRef, TxnTaxDetail, Line => InvoiceLine}
import com.jcube.quickbooks.model.{AccountResponse, EmptyId, MappingError}
import com.jcube.quickbooks.services.{AccountService, ItemService}


class AuditToInvoiceMapper[F[_] : MonadThrow](accountService: AccountService[F], itemService: ItemService[F]) {

  def map(auditRecord: AuditRecord): F[Invoice] = {
    val entity = auditRecord.what.entity
    val transaction = entity.TRANSACTION

    val taxAuditLines = transaction.toList.flatMap(_.lines.filter(_.detailType.contains(TAX)))
    val productAuditLines = transaction.toList.flatMap(_.lines.filter(_.`type`.contains(PRODUCT)))

    // todo potential optimization using parallel threads
    val invoiceItemLinesF = productAuditLines.map(buildInvoiceLine).sequence

    for {
      invoiceLines <- invoiceItemLinesF
      transaction <- transaction.map(_.pure).getOrElse(MappingError(s"No transactions for auditRecord ${auditRecord.what.id}").raiseError)
      taxLines <- taxAuditLines.map(buildInvoiceLineFromTax(_, transaction.id)).sequence
    } yield
      Invoice.create(
        docNumber = transaction.referenceNumber,
        line = invoiceLines,
        customerRef =
          CustomerRef(
            name = entity.TX_NAME,
            value = transaction.contactId
          ),
        txnTaxDetail = TxnTaxDetail(
          TaxLine = taxLines
        )
      )
  }

  private[mappers] def buildInvoiceLine(auditLine: Line): F[InvoiceLine] = for {
    account <- auditLine.accountId.map(accountId => accountService.get(AccountId(accountId))).getOrElse(EmptyId("AccountId", auditLine.id.some).raiseError)
    item <- auditLine.productId.map(id => itemService.get(ItemId(id))).getOrElse(EmptyId("ItemId", auditLine.id.some).raiseError)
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
          TaxRateRef = TaxRateRef(rateId.toString)
        )
      ).pure
    }.getOrElse(EmptyId("taxRateId", transactionId.some).raiseError)

  private[mappers] def buildSalesLineDetail(line: Line, accountRecord: AccountResponse, itemRecord: ItemResponse): SalesItemLineDetail = {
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
      ).some
    )
  }

  //  /*
  //  Links to payments applied to an Invoice object are returned in the response with LinkedTxn.TxnType set to Payment. Links to Payment transactions are established within the QuickBooks UI, only, and are available as read-only at the API level.
  //   */
  //  private[mappers] def buildLinkedTxns(transaction: Transaction) = {
  //    transaction.links.toList.flatMap(_.paymentLinks).map { link =>
  //      LinkedTxn(InvoiceIdlink.transactionId, Payment)
  //    }
  //  }
}
