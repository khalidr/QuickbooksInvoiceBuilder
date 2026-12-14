package com.jcube.quickbooks.mappers

import cats.effect.kernel.Async
import cats.implicits.{catsSyntaxApplicativeErrorId, catsSyntaxApplicativeId, catsSyntaxFlatMapOps, catsSyntaxOptionId, toFlatMapOps, toFunctorOps, toTraverseOps}
import com.jcube.quickbooks.model.Account.AccountId
import com.jcube.quickbooks.model.audit.DetailType.{DISCOUNT, TAX}
import com.jcube.quickbooks.model.audit.TransactionLineType.PRODUCT
import com.jcube.quickbooks.model.audit.{AuditRecord, Line, DetailType => AuditDetailType}
import com.jcube.quickbooks.model.online.Invoice.DocNumber
import com.jcube.quickbooks.model.online.Invoice.DocNumber.DefaultMarker
import com.jcube.quickbooks.model.online.Item.ItemId
import com.jcube.quickbooks.model.online.Item.ItemType.Category
import com.jcube.quickbooks.model.online.{BillEmail, CustomerRef, DetailType, DiscountLine, Invoice, Item, ItemAccountRef, ItemRef, SalesItemLine, SalesItemLineDetail, TaxLine, TaxLineDetail, TaxRate, TaxRateRef, TxnTaxDetail, Line => InvoiceLine}
import com.jcube.quickbooks.model.{AccountResponse, EmptyValue, GeneralError, MappingError, TaxCodeId}
import com.jcube.quickbooks.reporting.RestoredItemsCsvLogger
import com.jcube.quickbooks.services.{AccountService, ItemService, TaxCodeService, TaxRateService}
import org.typelevel.log4cats.slf4j.Slf4jLogger

class AuditToInvoiceMapper[F[_] : Async](accountService: AccountService[F],
                                         itemService: ItemService[F],
                                         taxCodeService: TaxCodeService[F],
                                         taxRateService: TaxRateService[F],
                                         csvLogger: RestoredItemsCsvLogger[F]) {
  private val logger = Slf4jLogger.getLogger[F]

  def map(auditRecord: AuditRecord): F[Invoice] = {
    val entity = auditRecord.what.entity
    val transaction = entity.TRANSACTION

    def linesOfType(detailType: AuditDetailType): List[Line] = transaction.toList.flatMap(_.lines.filter(_.detailType.contains(detailType)))

    val taxAuditLines = linesOfType(TAX)
    val discountAuditLines = linesOfType(DISCOUNT)
    val productAuditLines = transaction.toList.flatMap(_.lines.filter(_.`type`.contains(PRODUCT)))

    // todo potential optimization using parallel threads
    val auditProductIds = productAuditLines.flatMap(_.productId)
    val itemsF = getItems(auditProductIds)
    val invoiceItemLinesF = productAuditLines.map(buildSalesItemLine(_, itemsF)).sequence
    val discountLinesF = discountAuditLines.traverse(buildDiscountLine)

    for {
      invoiceLines <- invoiceItemLinesF
      transaction <- transaction.map(_.pure).getOrElse(MappingError(s"No transactions for auditRecord ${auditRecord.what.id}").raiseError)
      taxLines <- taxAuditLines.map(buildTaxLine(_, transaction.id, productAuditLines.flatMap(_.taxCodeId).headOption)).sequence
      discountLines <- discountLinesF
      refNumber <- transaction.referenceNumber.map(_.pure).getOrElse(GeneralError(s"ReferenceNumber missing for ${transaction.id}").raiseError)
    } yield {
      Invoice.create(
        docNumber = DocNumber(refNumber).withMarker(DefaultMarker),
        line = invoiceLines ++ discountLines,
        customerRef =
          CustomerRef(
            name = entity.TX_NAME,
            value = transaction.contactId.value
          ),
        txnTaxDetail = TxnTaxDetail(
          TaxLine = taxLines
        ),
        dueDate = transaction.dueDate,
        clientEmail = transaction.email.map(BillEmail.apply),
        txnDate = transaction.date
      )
    }
  }

  /**
   * Retrieves items based on the provided audit product IDs.
   * It fetches the items and their categories, then retrieves items in those categories.
   *
   * @param auditProductIds List of product IDs from the audit record.
   * @return A list of items including those in categories.
   */
    private def getItems(auditProductIds: List[String]): F[List[Item]] =
    for {
      items <- itemService.get(auditProductIds.map(ItemId.apply)).map(_.QueryResponse.Item)
      categories = items.filter(_.Type.contains(Category))
      itemsInCategories <- categories.traverse { category => itemService.getByCategory(category.Id) }.map(_.flatten)
    } yield items.diff(categories) ++ itemsInCategories

  private[mappers] def buildSalesItemLine(auditLine: Line, itemsF: F[List[Item]]): F[InvoiceLine] = for {
    account <- auditLine.accountId.map(accountId => accountService.get(AccountId(accountId))).getOrElse(EmptyValue("AccountId", auditLine.id).raiseError)
    items <- itemsF
    item <- findItemByProductId(auditLine.productId, items).map(_.pure).getOrElse(EmptyValue("ItemId", auditLine.id).raiseError)
    activeItem <-
      if (!item.Active)
        itemService.update(item.copy(Active = true))
          .flatTap(itemResponse =>
            logger.info(s"Restored item ${itemResponse.Item.Name} with id ${itemResponse.Item.Id}") >>
              csvLogger.logItem(itemResponse.Item.Id, itemResponse.Item.Name))
          .map(_.Item)
      else item.pure
    userEnteredHomeAmount <- auditLine.userEnteredHomeAmount.map(_.pure).getOrElse(EmptyValue("userEnteredHomeAmount", auditLine.id).raiseError)
  } yield
    SalesItemLine(
      DetailType = DetailType.SalesItemLineDetail,
      Amount = userEnteredHomeAmount,
      LineNum = auditLine.lineOrder.some,
      SalesItemLineDetail = buildSalesLineDetail(auditLine, account, activeItem),
      Description = auditLine.description
    )

  /**
     * Finds an item in the provided list by matching the given audit product ID.
     * It checks both the item's ID and its parent reference for a match.
     *
     * @param auditProductId Optional product ID from the audit line.
     * @param items List of items to search.
     * @return An Option containing the matching Item, if found.
     */
  private def findItemByProductId(auditProductId: Option[String], items: List[Item]): Option[Item] = {
    auditProductId.flatMap { productId =>
      items.find(item => (item.Id == ItemId(productId) && !item.Type.contains(Category)) || item.ParentRef.exists(_.value == ItemId(productId)))
    }
  }

  private[mappers] def buildTaxLine(taxAuditLine: Line, transactionId: String, maybeTaxCodeId: Option[TaxCodeId]): F[TaxLine] =
    taxAuditLine.taxRateId.traverse { rateId =>
      TaxLine(
        TaxLineDetail = TaxLineDetail(
          TaxRateRef = TaxRateRef(rateId, None)
        )
      ).pure
    }.flatMap {
      case None => buildTaxLineFromTaxCode(maybeTaxCodeId, transactionId, taxAuditLine)
      case Some(taxLine) => taxLine.pure
    }

  private def buildTaxLineFromTaxCode(maybeTaxCodeId: Option[TaxCodeId], transactionId: String, taxAuditLine: Line): F[TaxLine] = {
    maybeTaxCodeId match {
      case Some(taxCodeId) =>
        taxRatesForCode(taxCodeId).flatMap { taxRates =>
          taxAuditLine.rate.flatMap(rate => taxRates.find(_.RateValue == rate.value))
            .map { taxRate =>
              TaxLine(
                TaxLineDetail(
                  TaxRateRef(taxRate.Id, None)
                )
              ).pure
            }
            .getOrElse(GeneralError(s"Could not find a taxRate for taxCode $maybeTaxCodeId using ${taxAuditLine.rate}" +
              s" transactionId $transactionId line # ${taxAuditLine.lineOrder}").raiseError)
        }
      case None =>
        GeneralError(s"Both TaxCode and TaxRate are empty so cannot calculate tax for transactionId $transactionId line # ${taxAuditLine.lineOrder}").raiseError
    }
  }

  private def taxRatesForCode(taxCodeId: TaxCodeId): F[List[TaxRate]] =
    for {
      taxCode <- taxCodeService.get(taxCodeId)
      rateIds = taxCode.toList.flatMap(_.SalesTaxRateList.TaxRateDetail.map(_.TaxRateRef.value))
      taxRates <- taxRateService.get(rateIds: _*)
    } yield  taxRates

  private[mappers] def buildSalesLineDetail(line: Line, accountRecord: AccountResponse, itemRecord: Item): SalesItemLineDetail = {
    SalesItemLineDetail(
      ItemRef = ItemRef(
        name = itemRecord.Name,
        value = itemRecord.Id.value
      ).some,
      UnitPrice = line.quantity.map(line.userEnteredAmount.getOrElse(0.0) / _),
      Qty = line.quantity,
      ItemAccountRef = ItemAccountRef(
        name = accountRecord.Account.Id,
        value = accountRecord.Account.FullyQualifiedName
      ).some,
      DiscountAmt = None
    )
  }

  private[mappers] def buildDiscountLine(line: Line): F[DiscountLine] =
    line.amount.map {amount =>
      DiscountLine.forAmount(amount).pure
    }.getOrElse(EmptyValue("line.amount", None).raiseError)
}

