package com.jcube.quickbooks.mappers

import cats.effect.kernel.Async
import cats.implicits.{catsSyntaxApplicativeErrorId, catsSyntaxApplicativeId, catsSyntaxFlatMapOps, catsSyntaxOptionId, toFlatMapOps, toFunctorOps, toTraverseOps}
import com.jcube.quickbooks.model.Account.AccountId
import com.jcube.quickbooks.model.audit.DetailType.{DISCOUNT, TAX}
import com.jcube.quickbooks.model.audit.TransactionLineType.PRODUCT
import com.jcube.quickbooks.model.audit.{AuditRecord, Line, DetailType => AuditDetailType}
import com.jcube.quickbooks.model.online.Invoice.DocNumber
import com.jcube.quickbooks.model.online.Item.ItemId
import com.jcube.quickbooks.model.online.{BillEmail, CustomerRef, DetailType, DiscountLine, Invoice, Item, ItemAccountRef, ItemRef, SalesItemLine, SalesItemLineDetail, TaxLine, TaxLineDetail, TaxRateRef, TxnTaxDetail, Line => InvoiceLine}
import com.jcube.quickbooks.model.{AccountResponse, EmptyId, GeneralError, MappingError}
import com.jcube.quickbooks.reporting.RestoredItemsCsvLogger
import com.jcube.quickbooks.services.{AccountService, ItemService}
import org.typelevel.log4cats.slf4j.Slf4jLogger

class AuditToInvoiceMapper[F[_] : Async](accountService: AccountService[F], itemService: ItemService[F], csvLogger: RestoredItemsCsvLogger[F]) {
  private val logger = Slf4jLogger.getLogger[F]

  def map(auditRecord: AuditRecord): F[Invoice] = {
    val entity = auditRecord.what.entity
    val transaction = entity.TRANSACTION

    def linesOfType(detailType: AuditDetailType) = transaction.toList.flatMap(_.lines.filter(_.detailType.contains(detailType)))

    val taxAuditLines = linesOfType(TAX)
    val discountAuditLines = linesOfType(DISCOUNT)
    val productAuditLines = transaction.toList.flatMap(_.lines.filter(_.`type`.contains(PRODUCT)))

    // todo potential optimization using parallel threads
    val itemsIds = productAuditLines.flatMap(_.productId.map(ItemId.apply))
    val itemsF = itemService.get(itemsIds).map(_.QueryResponse.Item)
    val invoiceItemLinesF = productAuditLines.map(buildSalesItemLine(_, itemsF)).sequence
    val discountLinesF = discountAuditLines.traverse(buildDiscountLine)

    for {
      invoiceLines <- invoiceItemLinesF
      transaction <- transaction.map(_.pure).getOrElse(MappingError(s"No transactions for auditRecord ${auditRecord.what.id}").raiseError)
      taxLines <- taxAuditLines.map(buildTaxLine(_, transaction.id)).sequence
      discountLines <- discountLinesF
    } yield
      Invoice.create(
        docNumber = DocNumber(transaction.referenceNumber).withMarker("R:"),
        line = invoiceLines ++ discountLines,
        customerRef =
          CustomerRef(
            name = entity.TX_NAME,
            value = transaction.contactId.value
          ),
        txnTaxDetail = TxnTaxDetail(
          TaxLine = taxLines.flatten
        ),
        dueDate = transaction.dueDate,
        clientEmail = transaction.email.map(BillEmail.apply),
        txnDate = transaction.date
      )
  }

  private[mappers] def buildSalesItemLine(auditLine: Line, itemsF: F[List[Item]]): F[InvoiceLine] = for {
    account <- auditLine.accountId.map(accountId => accountService.get(AccountId(accountId))).getOrElse(EmptyId("AccountId", auditLine.id).raiseError)
    items <- itemsF
    item <- auditLine.productId.flatMap(id => items.find(_.Id == ItemId(id))).map(_.pure).getOrElse(EmptyId("ItemId", auditLine.id).raiseError)
    activeItem <-
      if (!item.Active)
        itemService.update(item.copy(Active = true))
          .flatTap(itemResponse =>
            logger.info(s"Restored item ${itemResponse.Item.Name} with id ${itemResponse.Item.Id}") >>
              csvLogger.logItem(itemResponse.Item.Id, itemResponse.Item.Name))
          .map(_.Item)
      else item.pure

  } yield
    SalesItemLine(
      DetailType = DetailType.SalesItemLineDetail,
      Amount = auditLine.userEnteredHomeAmount,
      LineNum = auditLine.lineOrder.some,
      SalesItemLineDetail = buildSalesLineDetail(auditLine, account, activeItem),
      Description = auditLine.description
    )

  private[mappers] def buildTaxLine(taxAuditLine: Line, transactionId: String): F[Option[TaxLine]] =
    taxAuditLine.taxRateId.traverse { rateId =>
      TaxLine(
        TaxLineDetail = TaxLineDetail(
          TaxRateRef = TaxRateRef(rateId.toString)
        )
      ).pure
    }.flatMap {
      case None if taxAuditLine.userEnteredAmount != 0 => GeneralError(s"TaxRateId was empty but there is a non-zero tax amount for transactionId $transactionId").raiseError
      case other => other.pure
    }


  private[mappers] def buildSalesLineDetail(line: Line, accountRecord: AccountResponse, itemRecord: Item): SalesItemLineDetail = {
    SalesItemLineDetail(
      ItemRef = ItemRef(
        name = itemRecord.Name,
        value = itemRecord.Id.value
      ).some,
      UnitPrice = line.quantity.map(line.userEnteredAmount / _),
      Qty = line.quantity,
      ItemAccountRef = ItemAccountRef(
        name = accountRecord.Account.Id,
        value = accountRecord.Account.FullyQualifiedName
      ).some,
      DiscountAmt = None
    )
  }

  private[mappers] def buildDiscountLine(line: Line): F[DiscountLine] = DiscountLine.forAmount(line.amount).pure
}

