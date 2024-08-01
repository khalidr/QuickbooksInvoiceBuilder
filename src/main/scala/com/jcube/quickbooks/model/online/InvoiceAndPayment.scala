package com.jcube.quickbooks.model.online

import com.jcube.quickbooks.model.online.Invoice.InvoiceId

case class InvoiceAndPayment[F[_]](invoice: Invoice, paymentFn: InvoiceId => F[List[SlimPayment]])
