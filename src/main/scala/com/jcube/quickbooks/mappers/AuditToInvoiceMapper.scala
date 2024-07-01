package com.jcube.quickbooks.mappers

import com.jcube.quickbooks.model.{Account, AppError}
import com.jcube.quickbooks.model.audit.{AuditRecord, Line, Transaction}
import com.jcube.quickbooks.model.online.{BillEmail, CustomerRef, DetailType, Invoice, SalesItemLineDetail, Line as InvoiceLine}

class AuditToInvoiceMapper(/*customers: List[Customer], */accounts: List[Account]) {

  private def map(auditRecord: AuditRecord): Either[List[AppError], Invoice] = {

    val entity = auditRecord.what.entity
    val transaction = entity.TRANSACTION
    
    Invoice(
      docNumber = transaction.referenceNumber,
      dueDate = transaction.dueDate,
      billEmail = BillEmail(transaction.email),
      customerRef = CustomerRef(value = transaction.contactId, name = entity.TX_NAME),
      line = mapLines(transaction.lines),
      linkedTxn = List.empty
    )

    ???
  }
  
  private def mapLines(auditLines: List[Line]): List[InvoiceLine] =
    auditLines.map {mapLine}
    
  private def mapLine(auditLine: Line): InvoiceLine = {
    InvoiceLine(
      salesItemLineDetail = mapSalesLineDetail(auditLine),
      detailType = DetailType.SalesItemLineDetail,
      amount = auditLine.userEnteredHomeAmount
    )
  }
  
  private def mapSalesLineDetail(transaction: Line): SalesItemLineDetail = {
    SalesItemLineDetail(
      
    )
  }

}

