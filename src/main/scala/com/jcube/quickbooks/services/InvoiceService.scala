/*
package com.jcube.quickbooks.services

import cats.data.{NonEmptyList, OptionT}
import cats.effect.Sync
import cats.syntax.flatMap._
import cats.syntax.functor._
import cats.syntax.option._
import cats.syntax.traverse._
import com.jcube.quickbooks.model.audit.{AuditRecord, Line, TransactionLineType}
import com.jcube.quickbooks.model.online.{BillEmail, CustomerRef, DetailType, Invoice, Item, ItemAccountRef, ItemRef, SalesItemLineDetail, Line as InvoiceLine}
import com.jcube.quickbooks.model.{Account, ItemNotFound}
import com.jcube.quickbooks.services.ErrorF
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger

trait InvoiceService[F[_]] {

  def create(auditRecord: AuditRecord): F[Invoice]

}

object InvoiceService {

  implicit def logger[F[_] : Sync]: Logger[F] = Slf4jLogger.getLogger[F]

  def apply[F[_] : ErrorF](itemService: ItemService[F],
                           accountService: AccountService[F]): InvoiceService[F] = new InvoiceService[F] {
    override def create(auditRecord: AuditRecord): F[Invoice] = {

      val entity = auditRecord.what.entity
      val transaction = entity.TRANSACTION

      for {
        invoiceLines <- mapLines(transaction.lines)
      } yield
        Invoice(
          docNumber = transaction.referenceNumber,
          dueDate = transaction.dueDate,
          billEmail = BillEmail(transaction.email),
          customerRef = CustomerRef(value = transaction.contactId, name = entity.TX_NAME),
          line = invoiceLines,
          linkedTxn = List.empty
        )
    }

    private def mapLines(auditLines: List[Line]): F[List[InvoiceLine]] =
      auditLines
        .filter(_.`type`.exists(_ == TransactionLineType.PRODUCT.toString))
        .traverse {
          toInvoiceLine
        }


    private def toInvoiceLine(line: Line): F[InvoiceLine] =
      for {
        item <- line.productId.map(itemService.get).sequence
        account <- line.accountId.map(accountService.get).sequence
        salesItemLine = mapSalesLineDetail(line, item, account)
      } yield
        InvoiceLine(
          salesItemLineDetail = salesItemLine,
          detailType = DetailType.SalesItemLineDetail,
          amount = line.userEnteredHomeAmount
        )

    // item will be empty if the productId for the auditLine is empty
    private def mapSalesLineDetail(line: Line, maybeItem: Option[Item], maybeAccount: Option[Account]): SalesItemLineDetail =
      SalesItemLineDetail(
        itemRef = maybeItem.map(item => ItemRef(item.Id, item.Name)),
        qty = line.quantity,
        unitPrice = line.rate.map(_.value),
        itemAccountRef = maybeAccount.map(account => ItemAccountRef(account.Id, account.FullyQualifiedName)),
        taxCodeRef = None,
        taxClassificationRef = None
      )

    //resultT.getOrRaise(NonEmptyList.of(ItemNotFound(line.productId.getOrElse("<empty_product_id>"))))
  }

}

object AuditRecordToInvoiceMapper {
  def map(item: Item, account: Account): Invoice = ???
}

*/
