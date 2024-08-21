package com.jcube.quickbooks.model.online

import cats.MonadThrow
import cats.implicits.toTraverseOps
import com.jcube.quickbooks.model.online.Invoice.InvoiceId

case class InvoiceWithPayments[F[_]](invoice: Invoice, paymentsToLinkFn: InvoiceId => F[List[Payment]])

object InvoiceWithPayments {
  def linkPaymentsToInvoice[F[_]:MonadThrow](invoiceId: InvoiceId, paymentList: List[Payment]): F[List[Payment]] =
    paymentList.traverse(_.withLinkedInvoice(invoiceId))
}


