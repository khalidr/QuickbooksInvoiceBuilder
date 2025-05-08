package com.jcube.quickbooks

package object reporting {
  val CustomerUrlPrefix = "https://qbo.intuit.com/app/customerdetail?nameId"
  val AuditUrlPrefix = "https://qbo.intuit.com/app/audithistory?txnId"
  val InvoiceUrlPrefix = "https://qbo.intuit.com/app/invoice?txnId"
  val PaymentUrlPrefix = "https://qbo.intuit.com/app/recvpayment?txnId"
  val DepositUrlPrefix = "https://qbo.intuit.com/app/deposit?txnId"
}
