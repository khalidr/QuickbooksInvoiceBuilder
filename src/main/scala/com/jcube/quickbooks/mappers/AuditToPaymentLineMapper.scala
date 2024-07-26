package com.jcube.quickbooks.mappers

import com.jcube.quickbooks.model.audit.Entity
import com.jcube.quickbooks.model.audit.PaymentLink.PaymentSourceColumn
import com.jcube.quickbooks.model.online.Invoice.InvoiceId
import com.jcube.quickbooks.model.online.Payment.PaymentId
import com.jcube.quickbooks.model.online.{LinkedTxn, PaymentLine, SlimPayment}

class AuditToPaymentLineMapper {

  // build PaymentLines to associate the payment with the invoice
  def map(entity: Entity, invoiceId: InvoiceId): List[SlimPayment] =
    for {
      link <- entity.TRANSACTION.links.toList.flatMap(_.paymentLinks).filter(_.sourceColumn == PaymentSourceColumn)
    } yield {
      SlimPayment(
        PaymentId(link.transactionId), PaymentLine(
          Amount = link.amount,
          LinkedTxn = List(
            LinkedTxn(
              invoiceId,
              TxnType = "Invoice"
            )
          )
        )
      )
    }
}

