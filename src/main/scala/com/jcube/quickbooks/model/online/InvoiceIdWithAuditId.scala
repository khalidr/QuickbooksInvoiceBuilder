package com.jcube.quickbooks.model.online

import com.jcube.quickbooks.model.audit.What.AuditId
import com.jcube.quickbooks.model.online.Invoice.InvoiceId

case class InvoiceIdWithAuditId(invoiceId: Option[InvoiceId], auditId: AuditId)
