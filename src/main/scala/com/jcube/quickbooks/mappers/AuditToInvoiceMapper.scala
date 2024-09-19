package com.jcube.quickbooks.mappers

import cats.MonadThrow
import cats.implicits.{catsSyntaxApplicativeErrorId, catsSyntaxApplicativeId, catsSyntaxOptionId, toFlatMapOps, toFunctorOps, toTraverseOps}
import com.jcube.quickbooks.model.Account.AccountId
import com.jcube.quickbooks.model.audit.DetailType.{DISCOUNT, TAX}
import com.jcube.quickbooks.model.audit.TransactionLineType.PRODUCT
import com.jcube.quickbooks.model.audit.{AuditRecord, Line, DetailType => AuditDetailType}
import com.jcube.quickbooks.model.online.Invoice.DocNumber
import com.jcube.quickbooks.model.online.ItemResponse.ItemId
import com.jcube.quickbooks.model.online.{BillEmail, CustomerRef, DetailType, DiscountLine, Invoice, ItemAccountRef, ItemRef, ItemResponse, SalesItemLine, SalesItemLineDetail, TaxLine, TaxLineDetail, TaxRateRef, TxnTaxDetail, Line => InvoiceLine}
import com.jcube.quickbooks.model.{AccountResponse, EmptyId, MappingError}
import com.jcube.quickbooks.services.{AccountService, ItemService}

class AuditToInvoiceMapper[F[_] : MonadThrow](accountService: AccountService[F], itemService: ItemService[F]) {

  def map(auditRecord: AuditRecord): F[Invoice] = {
    val entity = auditRecord.what.entity
    val transaction = entity.TRANSACTION

    def linesOfType(detailType: AuditDetailType) = transaction.toList.flatMap(_.lines.filter(_.detailType.contains(detailType)))
    val taxAuditLines = linesOfType(TAX)
    val discountAuditLines = linesOfType(DISCOUNT)
    val productAuditLines = transaction.toList.flatMap(_.lines.filter(_.`type`.contains(PRODUCT)))

    // todo potential optimization using parallel threads
    val invoiceItemLinesF = productAuditLines.map(buildSalesItemLine).sequence
    val discountLinesF = discountAuditLines.traverse(buildDiscountLine)

    for {
      invoiceLines <- invoiceItemLinesF
      transaction <- transaction.map(_.pure).getOrElse(MappingError(s"No transactions for auditRecord ${auditRecord.what.id}").raiseError)
      taxLines <- taxAuditLines.map(buildTaxLine(_, transaction.id)).sequence
      discountLines <- discountLinesF
    } yield
      Invoice.create(
        docNumber = DocNumber(transaction.referenceNumber),
        line = invoiceLines.flatten ++ discountLines,
        customerRef =
          CustomerRef(
            name = entity.TX_NAME,
            value = transaction.contactId.value
          ),
        txnTaxDetail = TxnTaxDetail(
          TaxLine = taxLines
        ),
        dueDate = transaction.dueDate,
        clientEmail = transaction.email.map(BillEmail),
        txnDate = transaction.date
      )
  }

  private[mappers] def buildSalesItemLine(auditLine: Line): F[Option[InvoiceLine]] = for {
    account <- auditLine.accountId.map(accountId => accountService.get(AccountId(accountId))).getOrElse(EmptyId("AccountId", auditLine.id).raiseError)
    maybeItem <- auditLine.productId.map(id => itemService.get(ItemId(id))).getOrElse(EmptyId("ItemId", auditLine.id).raiseError)
  } yield
    buildSalesLineDetail(auditLine, account, maybeItem).map { lineDetail =>
      SalesItemLine(
        DetailType = DetailType.SalesItemLineDetail,
        Amount = auditLine.userEnteredHomeAmount,
        LineNum = auditLine.lineOrder.some,
        SalesItemLineDetail = lineDetail,
        Description = auditLine.description
      )
    }

  private[mappers] def buildTaxLine(auditLine: Line, transactionId: String): F[TaxLine] =
    auditLine.taxRateId.map { rateId =>
      TaxLine(
        TaxLineDetail = TaxLineDetail(
          TaxRateRef = TaxRateRef(rateId.toString)
        )
      ).pure
    }.getOrElse(EmptyId("taxRateId", transactionId.some).raiseError)

  private[mappers] def buildSalesLineDetail(line: Line, accountRecord: AccountResponse, itemRecord: ItemResponse): Option[SalesItemLineDetail] = {
    if (itemRecord.Item.Active.contains(true)) {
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
        DiscountAmt = None
      ).some
    }
    else
      None
  }

  private[mappers] def buildDiscountLine(line: Line): F[DiscountLine] = DiscountLine.forAmount(line.amount).pure
}
