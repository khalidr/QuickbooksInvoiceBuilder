package com.jcube.quickbooks.model.online

import com.jcube.quickbooks.model.audit.What.AuditId

case class InvoiceWithAuditId(invoice: Option[Invoice], auditId: AuditId)
