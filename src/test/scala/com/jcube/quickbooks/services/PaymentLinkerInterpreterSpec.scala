package com.jcube.quickbooks.services

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.jcube.quickbooks.model.online.Invoice.DocNumber
import com.jcube.quickbooks.model.online.{CustomerRef, Deposit, Invoice, InvoiceAndPayments, InvoiceWithLinkedPayments, Payment, TxnTaxDetail}
import com.jcube.quickbooks.reporting.{DepositLogger, PaymentLinkerCsvLogger}
import org.mockito.{ArgumentMatchersSugar, IdiomaticMockito}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.SelfAwareStructuredLogger
import org.typelevel.log4cats.slf4j.Slf4jLogger

class PaymentLinkerInterpreterSpec extends AnyFlatSpec with Matchers with IdiomaticMockito with ArgumentMatchersSugar {

  implicit val logger: SelfAwareStructuredLogger[IO] = Slf4jLogger.getLogger[IO]

 /* "PaymentLinkerInterpreter" should "link payments to invoices and handle errors" ignore {
    val paymentService = mock[PaymentService[IO]]
    val depositService = mock[DepositService[IO]]
    val paymentsProvider = mock[UnappliedPaymentsProvider[IO]]
    val csvLogger = mock[PaymentLinkerCsvLogger[IO]]
    val depositLogger = mock[DepositLogger[IO]]

    val paymentLinker = new PaymentLinkerInterpreter[IO](
      paymentService,
      depositService,
      paymentsProvider,
      dryRun = false,
      csvLogger,
      depositLogger
    )

    val invoice = Invoice(
      Id = Some(Invoice.InvoiceId("invoice1")),
      DocNumber = DocNumber("123"),
      Line = List.empty,
      TxnTaxDetail = TxnTaxDetail(List.empty),
      CustomerRef = CustomerRef("customer1", None),
      DueDate = None,
      BillEmail = None,
      TxnDate = None,
      Balance = None,
      SyncToken = None
    )
    val payment = Payment(
      Id = Payment.PaymentId("payment1"),
      PaymentRefNum = None,
      TotalAmt = None,
      UnappliedAmt = Some(22.1),
      ProcessPayment = None,
      domain = None,
      sparse = None,
      SyncToken = None,
      TxnDate = None,
      CurrencyRef = None,
      Line = List.empty,
      CustomerRef = None,
      DepositToAccountRef = None,
      //LineEx = Some(Json.obj()),
      ProjectRef = None,
      MetaData = None,
      LinkedTxn = None
    )
    val deposit = Deposit(
      Id = Deposit.DepositId("deposit1"),
      domain = "domain",
      sparse = false,
      SyncToken = "1",
      MetaData = Deposit.MetaData("2023-01-01", "2023-01-01"),
      TxnDate = "2023-01-01",
      CurrencyRef = Deposit.CurrencyRef("USD", "USD"),
      Line = List.empty,
      TxnTaxDetail = None,
      DepositToAccountRef = Deposit.DepositToAccountRef("account1", "account1"),
      TotalAmt = 100.0
    )
    val invoices = List(invoice)
    val invoiceAndPayments = InvoiceAndPayments(invoice, List(payment))

    paymentsProvider.retrieveUnappliedPayments(invoices) returns IO.pure(List(invoiceAndPayments))
    paymentService.update(payment) returns IO.unit
    csvLogger.log(invoice, payment, dryRun = false) returns IO.unit
    //csvLogger.logFailure(*,*,*) returns IO.unit
    depositService.getDeposit(Deposit.DepositId("deposit1")) returns IO.pure(deposit)
    depositService.updateDeposit(deposit.toSparseDepositUpdate) returns IO.pure(deposit)
    depositLogger.log(payment.Id, deposit) returns IO.unit

    val result = paymentLinker.linkPaymentsToInvoices(invoices).unsafeRunSync()

    result shouldBe List(invoiceAndPayments)
  }

  it should "unlink and relink deposits from payments" in {
    val paymentService = mock[PaymentService[IO]]
    val depositService = mock[DepositService[IO]]
    val paymentsProvider = mock[UnappliedPaymentsProvider[IO]]
    val csvLogger = mock[PaymentLinkerCsvLogger[IO]]
    val depositLogger = mock[DepositLogger[IO]]

    val paymentLinker = new PaymentLinkerInterpreter[IO](
      paymentService,
      depositService,
      paymentsProvider,
      dryRun = false,
      csvLogger,
      depositLogger
    )

    val deposit = Deposit(
      Id = Deposit.DepositId("deposit1"),
      domain = "domain",
      sparse = false,
      SyncToken = "1",
      MetaData = Deposit.MetaData("2023-01-01", "2023-01-01"),
      TxnDate = "2023-01-01",
      CurrencyRef = Deposit.CurrencyRef("USD", "USD"),
      Line = List.empty,
      TxnTaxDetail = None,
      DepositToAccountRef = Deposit.DepositToAccountRef("account1", "account1"),
      TotalAmt = 100.0
    )
    val payment = Payment(
      Id = Payment.PaymentId("payment1"),
      PaymentRefNum = None,
      TotalAmt = None,
      UnappliedAmt = None,
      ProcessPayment = None,
      domain = None,
      sparse = None,
      SyncToken = None,
      TxnDate = None,
      CurrencyRef = None,
      Line = List.empty,
      CustomerRef = None,
      DepositToAccountRef = None,
      //LineEx = Some(Json.obj()),
      ProjectRef = None,
      MetaData = None,
      LinkedTxn = None
    )
    val invoice = Invoice(
      Id = Some(Invoice.InvoiceId("invoice1")),
      DocNumber = DocNumber("123"),
      Line = List.empty,
      TxnTaxDetail = TxnTaxDetail(List.empty),
      CustomerRef = CustomerRef("customer1", None),
      DueDate = None,
      BillEmail = None,
      TxnDate = None,
      Balance = None,
      SyncToken = None
    )
    val invoiceAndPayments = InvoiceAndPayments(invoice, List(payment))

    depositService.getDeposit(Deposit.DepositId("deposit1")) returns IO.pure(deposit)
    depositService.updateDeposit(deposit.toSparseDepositUpdate) returns IO.pure(deposit)
    depositLogger.log(payment.Id, deposit) returns IO.unit
    csvLogger.log(*,*) returns IO.unit
    csvLogger.logFailure(*,*,*) returns IO.unit

    val result: Unit = paymentLinker.updatePaymentsWithLinkedInvoices(List(InvoiceWithLinkedPayments(invoice, List(payment)))).unsafeRunSync()

    result shouldBe ()
  }*/
}
