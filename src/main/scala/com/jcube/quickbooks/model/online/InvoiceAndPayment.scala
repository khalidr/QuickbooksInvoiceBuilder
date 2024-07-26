package com.jcube.quickbooks.model.online

import com.jcube.quickbooks.model.online.Invoice.InvoiceId

case class InvoiceAndPayment(invoice: Invoice, paymentFn: InvoiceId => List[SlimPayment])
