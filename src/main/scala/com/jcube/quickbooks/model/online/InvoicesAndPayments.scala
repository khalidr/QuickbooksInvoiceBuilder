package com.jcube.quickbooks.model.online

case class InvoicesAndPayments(invoice: Invoice, payments: List[Payment]) {
  private val totalPayments: Double = payments.flatMap(_.UnappliedAmt).sum
  val balancePaidInFull: Boolean = invoice.Balance.contains(totalPayments)
  val paymentsLinked: Boolean = payments.exists(_.isLinkedToInvoice)
}
