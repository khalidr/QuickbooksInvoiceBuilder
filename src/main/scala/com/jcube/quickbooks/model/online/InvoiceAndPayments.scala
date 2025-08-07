package com.jcube.quickbooks.model.online

import com.jcube.quickbooks.model.audit.What.AuditId
import com.jcube.quickbooks.services.UnappliedPaymentsProvider.PotentialPayment

case class InvoiceAndPayments(invoice: Invoice, payments: List[Payment]) {
  private val totalPayments: Double = payments.flatMap(_.UnappliedAmt).sum
  val balancePaidInFull: Boolean = invoice.Balance.exists(totalPayments >= _)
  val paymentsLinked: Boolean = payments.exists(_.isLinkedToInvoice)
}

case class InvoiceWithUnappliedAndAuditPayments(invoice: Invoice, payments: List[Payment], auditPayments: List[PotentialPayment], auditId: AuditId) {
  private val totalPayments: Double = payments.flatMap(_.UnappliedAmt).sum
  val balancePaidInFull: Boolean = invoice.Balance.contains(totalPayments)
  val paymentsLinked: Boolean = payments.exists(_.isLinkedToInvoice)

  val invoiceAndPayments: InvoiceAndPayments = InvoiceAndPayments(invoice, payments)
}

case class InvoiceWithLinkedPayments(invoice: Invoice, linkedPayments: List[Payment]) {
  val balancePaidInFull: Boolean = InvoiceAndPayments(invoice = invoice, payments = linkedPayments).balancePaidInFull
}
