package com.jcube.quickbooks

import com.jcube.quickbooks.model.audit.What.AuditId
import com.jcube.quickbooks.model.online.Invoice

package object reporting {
  val CustomerUrlPrefix = "https://qbo.intuit.com/app/customerdetail?nameId"
  val AuditUrlPrefix = "https://qbo.intuit.com/app/audithistory?txnId"
  val InvoiceUrlPrefix = "https://qbo.intuit.com/app/invoice?txnId"
  val PaymentUrlPrefix = "https://qbo.intuit.com/app/recvpayment?txnId"
  val DepositUrlPrefix = "https://qbo.intuit.com/app/deposit?txnId"

  implicit class InvoiceOps(val invoice: Invoice) extends AnyVal {
    def customerUrl: String = s"$CustomerUrlPrefix=${invoice.CustomerRef.value}"
    def invoiceUrl: Option[String] = invoice.Id.map(id => s"$InvoiceUrlPrefix=$id")
    def auditUrl: Option[String] = invoice.Id.map(id => s"$AuditUrlPrefix=$id")
  }

  implicit class AuditIdOps(val auditId: AuditId) extends AnyVal {
    def toAuditUrl: String = s"$AuditUrlPrefix=${auditId.value}"
  }
}
