package com.jcube.quickbooks

object PaymentApplication {

  // ------------------------------------------
  // Domain Classes
  // ------------------------------------------
  case class Payment(id: String, amount: BigDecimal)
  case class Invoice(id: String, amountDue: BigDecimal) {
    def isFullyPaid: Boolean = amountDue <= 0
  }

  // Tracks usage for one invoice: (paymentId, amountUsed)
  type PaymentUsage = (String, BigDecimal)

  // Simple logger (plain string concatenation only)
  object Logger {
    def warn(msg: String): Unit = println("[WARN] " + msg)
    def info(msg: String): Unit = println("[INFO] " + msg)
  }

  // ------------------------------------------
  // Public API
  // ------------------------------------------

  /**
   * Applies payments to invoices in two passes.
   *
   * (1) In each pass, for each invoice in chronological order:
   *     (a) Attempt to find an exact-match payment for the invoice's full balance.
   *     (b) If no exact match, skip any larger payments and apply only smaller or equal payments fully.
   *
   * (2) If there are still unpaid invoices and leftover payments after two passes, log a warning.
   *
   * (3) Log the final usage of each invoice (which payments were applied).
   *
   * @return (finalInvoices, leftoverPayments, usageMap)
   *         usageMap: invoiceId -> List of (paymentId, amountUsed)
   */
  def applyPayments(
                     payments: List[Payment],
                     invoices: List[Invoice]
                   ): (List[Invoice], List[Payment], Map[String, List[PaymentUsage]]) = {

    // Sort to simulate chronological order by ID
    val sortedPayments = payments.sortBy(_.id)
    val sortedInvoices = invoices.sortBy(_.id)

    // First pass
    val (pass1Invoices, pass1Leftover, pass1Usage) =
      applyPaymentsOnce(sortedPayments, sortedInvoices)

    // Second pass
    val (pass2Invoices, pass2Leftover, pass2Usage) =
      applyPaymentsOnce(pass1Leftover, pass1Invoices)

    // Combine usage from both passes
    val combinedUsage = pass2Usage.foldLeft(pass1Usage) {
      case (acc, (invId, usageList2)) =>
        val existing = acc.getOrElse(invId, Nil)
        acc.updated(invId, existing ++ usageList2)
    }

    // If there's still unpaid invoices and leftover payments, log a warning
    val unpaid = pass2Invoices.filterNot(_.isFullyPaid)
    if (unpaid.nonEmpty && pass2Leftover.nonEmpty) {
      Logger.warn("After two passes, there are still open invoices and leftover payments.")
      val leftoverIds = pass2Leftover.map(_.id).mkString(", ")
      val unpaidIds   = unpaid.map(_.id).mkString(", ")
      Logger.warn("Leftover payments: " + leftoverIds)
      Logger.warn("Unpaid invoices: " + unpaidIds)
    }

    // Log usage for each invoice
    pass2Invoices.foreach { inv =>
      val usageList = combinedUsage.getOrElse(inv.id, Nil)
      val usageStr = usageList.map { case (pid, amt) => pid + "(" + amt + ")" }.mkString(", ")
      Logger.info("Invoice " + inv.id + " final amountDue: " + inv.amountDue +
        ". Applied payments: " + usageStr)
    }

    (pass2Invoices, pass2Leftover, combinedUsage)
  }

  // ------------------------------------------
  // Single Pass
  // ------------------------------------------

  /**
   * Single pass of invoice payment:
   *   - For each invoice in sorted order:
   *     (a) Attempt exact-match with leftover payments
   *     (b) If none matches exactly, apply only smaller-or-equal leftover payments.
   * @return (updatedInvoices, leftoverPayments, usageMap)
   */
  private def applyPaymentsOnce(
                                 payments: List[Payment],
                                 invoices: List[Invoice]
                               ): (List[Invoice], List[Payment], Map[String, List[PaymentUsage]]) = {

    var leftoverPayments = payments
    var updatedInvoices  = List.empty[Invoice]
    var usageMap         = Map.empty[String, List[PaymentUsage]]

    for (invoice <- invoices) {
      var invoiceLeft  = invoice.amountDue
      var invoiceUsage = List.empty[PaymentUsage]

      // 1) Attempt EXACT MATCH
      val exactIndex = leftoverPayments.indexWhere(p => p.amount == invoiceLeft)
      if (invoiceLeft > 0 && exactIndex >= 0) {
        // Found a payment that exactly matches
        val exactPayment = leftoverPayments(exactIndex)
        invoiceUsage = invoiceUsage :+ (exactPayment.id -> exactPayment.amount)
        invoiceLeft  = 0
        // Remove that payment from leftover
        leftoverPayments =
          leftoverPayments.take(exactIndex) ++ leftoverPayments.drop(exactIndex + 1)

      } else {
        // 2) Skip-larger and apply only smaller/equal leftover payments
        val newLeftover = List.newBuilder[Payment]

        for (pay <- leftoverPayments) {
          if (invoiceLeft > 0) {
            if (pay.amount <= invoiceLeft) {
              // Apply it fully
              invoiceLeft -= pay.amount
              invoiceUsage = invoiceUsage :+ (pay.id -> pay.amount)
            } else {
              // Payment is bigger => skip for this invoice
              newLeftover += pay
            }
          } else {
            // Invoice is fully paid -> keep payments in leftover
            newLeftover += pay
          }
        }
        leftoverPayments = newLeftover.result()
      }

      updatedInvoices :+= invoice.copy(amountDue = invoiceLeft)
      usageMap += (invoice.id -> invoiceUsage)
    }

    (updatedInvoices, leftoverPayments, usageMap)
  }

  // ------------------------------------------
  // Demo (Main)
  // ------------------------------------------
  def main(args: Array[String]): Unit = {
    val payments = List(
      Payment("p1", 40),
      Payment("p2", 40),
      //Payment("p2", 50),
      Payment("p3", 200),
      //Payment("p4", 80),
      Payment("p5", 120),
      Payment("p5", 40),

    )

    val invoices = List(
      Invoice("i1", 80),
      Invoice("i2", 120),
      Invoice("i3", 150)
    )

    val (finalInvoices, leftover, usageMap) = applyPayments(payments, invoices)

    Logger.info("=== Usage Map ===")
    usageMap.foreach { case (invId, usageList) =>
      val usageDesc = usageList.map { case (pid, amt) => pid + "(" + amt + ")" }.mkString(", ")
      Logger.info(invId + s"(${invoices.find(_.id == invId).get.amountDue})"   + " -> " + usageDesc)
    }

    if (leftover.nonEmpty) {
      Logger.info("=== Leftover Payments ===")
      leftover.foreach { p =>
        Logger.info("Payment " + p.id + " => " + p.amount)
      }
    }

    Logger.info("=== Final Invoice States ===")
    finalInvoices.foreach { i =>
      Logger.info(i.id + " => " + i.amountDue)
    }
  }
}

//-------------------------------


import java.time.LocalDate

// ------------------------------------------
// Domain Types (from your prompt)
// ------------------------------------------
case class PaymentId(value: String)
case class AccountRef(value: String)
case class CustomerRef(value: String)
case class MetaData(value: String)
case class CurrencyRef(value: String)
case class PaymentLine(value: String)

case class Payment(
                    CustomerRef: Option[CustomerRef],
                    DepositToAccountRef: Option[AccountRef],
                    PaymentRefNum: Option[String],
                    TotalAmt: Option[Double],
                    UnappliedAmt: Option[Double],  // We'll interpret this as the available amount for invoice payment
                    ProcessPayment: Option[Boolean],
                    domain: Option[String],
                    sparse: Option[Boolean],
                    Id: PaymentId,                 // Payment unique identifier
                    SyncToken: Option[String],
                    MetaData: Option[MetaData],
                    TxnDate: Option[String],
                    CurrencyRef: Option[CurrencyRef],
                    Line: List[PaymentLine]
                  )

case class InvoiceId(value: String)
case class DocNumber(value: String)
case class Line(value: String)
case class BillEmail(value: String)
case class TxnTaxDetail(value: String)

case class Invoice(
                    SyncToken: Option[String],
                    Id: Option[InvoiceId],
                    DocNumber: DocNumber,
                    Line: List[Line],
                    TxnTaxDetail: TxnTaxDetail,
                    CustomerRef: CustomerRef,
                    DueDate: Option[LocalDate],
                    BillEmail: Option[BillEmail],
                    TxnDate: Option[LocalDate],
                    Balance: Option[Double] // We'll interpret this as the invoice's unpaid amount
                  )

// ------------------------------------------
// Implementation
// ------------------------------------------
object PaymentApplication1 {

  /** Records how much of a particular Payment was applied to an Invoice.
   *   - `paymentId`: The ID of the Payment
   *   - `amountUsed`: How much of UnappliedAmt was applied
   */
  type PaymentUsage = (String, Double)

  // Simple logger with plain string concatenation
  object Logger {
    def warn(msg: String): Unit = println("[WARN] " + msg)
    def info(msg: String): Unit = println("[INFO] " + msg)
  }

  /**
   * Applies payments to invoices in **two passes**, with the rule:
   *  1) For each invoice, in chronological order:
   *     (a) Try to find a payment with `UnappliedAmt == invoice.Balance` (exact match).
   *     (b) If no exact match, apply (and remove) any smaller-or-equal payments, skipping larger ones.
   *  2) If leftover payments and unpaid invoices remain after two passes, log a warning.
   *  3) Return (updatedInvoices, leftoverPayments, usageMap), where usageMap is invoiceId -> list of (PaymentId, amountUsed).
   */
  def applyPayments(
                     payments: List[Payment],
                     invoices: List[Invoice]
                   ): (List[Invoice], List[Payment], Map[String, List[PaymentUsage]]) = {

    // Sort payments & invoices by their ID values (or some date, if you prefer)
    // Here, we assume Payment.Id.value and Invoice.Id.map(_.value)
    val sortedPayments = payments.sortBy(_.Id.value)
    val sortedInvoices = invoices.sortBy(inv => inv.Id.map(_.value).getOrElse(""))

    // --------
    // Pass 1
    // --------
    val (pass1Invoices, pass1Leftover, usage1) =
      applyPaymentsOnce(sortedPayments, sortedInvoices)

    // --------
    // Pass 2
    // --------
    val (pass2Invoices, pass2Leftover, usage2) =
      applyPaymentsOnce(pass1Leftover, pass1Invoices)

    // Combine usage from both passes
    val combinedUsage = usage2.foldLeft(usage1) {
      case (acc, (invoiceId, usageList2)) =>
        val prev = acc.getOrElse(invoiceId, Nil)
        acc.updated(invoiceId, prev ++ usageList2)
    }

    // If leftover payments remain while some invoices are still unpaid, warn
    val unpaid = pass2Invoices.filterNot(isFullyPaid)
    if (unpaid.nonEmpty && pass2Leftover.nonEmpty) {
      Logger.warn("After two passes, there are still open invoices and leftover payments.")
      val leftoverIds = pass2Leftover.map(_.Id.value).mkString(", ")
      val unpaidIds   = unpaid.flatMap(_.Id.map(_.value)).mkString(", ")
      Logger.warn("Leftover payments: " + leftoverIds)
      Logger.warn("Unpaid invoices: " + unpaidIds)
    }

    // Log usage results for each invoice
    pass2Invoices.foreach { inv =>
      val invId   = inv.Id.map(_.value).getOrElse("NO_ID")
      val bal     = inv.Balance.getOrElse(0.0)
      val usage   = combinedUsage.getOrElse(invId, Nil)
      val usageStr= usage.map { case (pid, amt) => pid + "(" + amt + ")" }.mkString(", ")
      Logger.info("Invoice " + invId + " final balance: " + bal +
        ". Applied payments: " + usageStr)
    }

    (pass2Invoices, pass2Leftover, combinedUsage)
  }

  // -----------------------------------------------------------------
  // Single Pass: applying leftover payments to each invoice in order
  // -----------------------------------------------------------------
  private def applyPaymentsOnce(
                                 payments: List[Payment],
                                 invoices: List[Invoice]
                               ): (List[Invoice], List[Payment], Map[String, List[PaymentUsage]]) = {

    // We'll fold over all invoices, carrying:
    //   1) leftover payments
    //   2) updated invoices
    //   3) usage map
    val (finalLeftover, finalInvoices, usageMap) =
      invoices.foldLeft(
        (payments, List.empty[Invoice], Map.empty[String, List[PaymentUsage]])
      ) {
        case ((currLeftover, updatedInvs, usageSoFar), invoice) =>
          val (updInvoice, newLeftover, invoiceUsage) =
            paySingleInvoice(invoice, currLeftover)

          // Merge invoiceUsage for this invoice into usageSoFar
          val invIdStr = invoice.Id.map(_.value).getOrElse("NO_ID")
          val newUsageMap = usageSoFar.updated(invIdStr, invoiceUsage)

          (newLeftover, updatedInvs :+ updInvoice, newUsageMap)
      }

    (finalInvoices, finalLeftover, usageMap)
  }

  /**
   * Pay a single Invoice by:
   *   1) Attempting exact match (Payment.UnappliedAmt == Invoice.Balance).
   *   2) If no exact match, skip-larger logic: apply payments that are <= the invoice’s needed balance.
   */
  private def paySingleInvoice(
                                invoice: Invoice,
                                leftover: List[Payment]
                              ): (Invoice, List[Payment], List[PaymentUsage]) = {

    // If the invoice is fully paid or leftover is empty, no change
    if (isFullyPaid(invoice) || leftover.isEmpty) {
      (invoice, leftover, Nil)
    } else {
      val invoiceBal = invoice.Balance.getOrElse(0.0)
      // 1) Look for an exact match
      val exactIdx = leftover.indexWhere(p => p.UnappliedAmt.getOrElse(0.0) == invoiceBal)

      if (exactIdx >= 0 && invoiceBal > 0) {
        // Found a Payment with exact UnappliedAmt
        val exactPayment = leftover(exactIdx)
        // Apply it
        val usedAmount   = exactPayment.UnappliedAmt.getOrElse(0.0)
        val updatedInv   = invoice.copy(Balance = Some(0.0))    // fully paid
        val usage        = List((exactPayment.Id.value, usedAmount))

        // Remove that payment from leftover
        val newLeftover =
          leftover.take(exactIdx) ++ leftover.drop(exactIdx + 1)

        (updatedInv, newLeftover, usage)

      } else {
        // 2) Skip-larger logic: apply each leftover payment that is <= invoiceBal
        val (newInvBal, finalLeftover, usage) =
          applySkipLarger(invoiceBal, leftover)

        val updatedInv = invoice.copy(Balance = Some(newInvBal))
        (updatedInv, finalLeftover, usage)
      }
    }
  }

  /**
   * Skip-larger approach:
   *   - If Payment.UnappliedAmt <= invoiceLeft, apply fully & remove from leftover.
   *   - Else keep it (skip for this invoice).
   * Recursively process leftover list in order.
   *
   * @param invoiceLeft Current needed balance for the invoice
   * @param leftover    All leftover payments
   * @return (finalInvoiceBal, finalLeftover, usageList)
   */
  private def applySkipLarger(
                               invoiceLeft: Double,
                               leftover: List[Payment]
                             ): (Double, List[Payment], List[PaymentUsage]) = {

    // If the invoice is fully satisfied or no leftover, do nothing
    if (invoiceLeft <= 0 || leftover.isEmpty) {
      (invoiceLeft, leftover, Nil)
    } else {
      val head = leftover.head
      val tail = leftover.tail
      val amt  = head.UnappliedAmt.getOrElse(0.0)

      if (amt <= 0) {
        // Payment is zero or negative, skip it automatically
        applySkipLarger(invoiceLeft, tail) match {
          case (finBal, finLeft, usage) =>
            (finBal, head :: finLeft, usage) // Keep the zero-amount payment in leftover if you want
        }

      } else if (amt <= invoiceLeft) {
        // Apply this payment
        val newInvLeft = invoiceLeft - amt
        val usageEntry = (head.Id.value, amt)

        // Recurse to see if we can apply more from tail
        val (finBal, finLeft, usageTail) = applySkipLarger(newInvLeft, tail)
        (finBal, finLeft, usageEntry :: usageTail)

      } else {
        // Payment is bigger => skip it for this invoice
        val (finBal, finLeft, usageTail) = applySkipLarger(invoiceLeft, tail)
        (finBal, head :: finLeft, usageTail)
      }
    }
  }

  /**
   * Utility: check if an invoice is fully paid
   */
  private def isFullyPaid(inv: Invoice): Boolean = {
    inv.Balance.getOrElse(0.0) <= 0
  }

  /**
   * Attempts to find one subset of `payments` that sums exactly to `target`.
   *
   * @param payments the list of Payment objects
   * @param target   the desired sum of Payment.unappliedPayment
   * @return         an Option containing one valid subset (of Payment objects) if it exists, otherwise None
   */
  def findSubsetSum(payments: List[Payment], target: Double): Option[List[Payment]] = {

    /**
     * A helper backtracking function.
     *
     * @param remainingPayments  the remaining payments to consider
     * @param currentSum         the sum of the selected payments so far
     * @param currentSubset      the selected subset of payments so far
     */
    def backtrack(
                   remainingPayments: List[Payment],
                   currentSum: Double,
                   currentSubset: List[Payment]
                 ): Option[List[Payment]] = {

      // If we've hit the target sum exactly, return the current subset
      if (currentSum == target) {
        return Some(currentSubset)
      }

      // If we've run out of payments or exceeded the target sum, no valid subset on this path
      if (remainingPayments.isEmpty || currentSum > target) {
        return None
      }

      // Take the head of the remaining list
      val next = remainingPayments.head

      // 1. Try including `next` in the subset
      backtrack(
        remainingPayments.tail,
        currentSum + next.UnappliedAmt.getOrElse(0.0),
        next :: currentSubset
      ) match {
        case Some(foundSubset) =>
          // If we found a valid subset, return it
          Some(foundSubset)
        case None =>
          // 2. Otherwise, try skipping `next`
          backtrack(
            remainingPayments.tail,
            currentSum,
            currentSubset
          )
      }
    }

    // Start backtracking with empty subset and zero sum
    backtrack(payments, 0.0, Nil).map(_.reverse)
  }

  // ---------------------------------------------
  // Example usage in main
  // ---------------------------------------------
  def main(args: Array[String]): Unit = {

    // Example data
    val payments = List(
      Payment(
        CustomerRef = None,
        DepositToAccountRef = None,
        PaymentRefNum = Some("p1"),
        TotalAmt = Some(100.0),
        UnappliedAmt = Some(40.0),
        ProcessPayment = None,
        domain = None,
        sparse = None,
        Id = PaymentId("p1"),
        SyncToken = None,
        MetaData = None,
        TxnDate = None,
        CurrencyRef = None,
        Line = Nil
      ),
      Payment(
        CustomerRef = None,
        DepositToAccountRef = None,
        PaymentRefNum = Some("p2"),
        TotalAmt = Some(50.0),
        UnappliedAmt = Some(40.0),
        ProcessPayment = None,
        domain = None,
        sparse = None,
        Id = PaymentId("p2"),
        SyncToken = None,
        MetaData = None,
        TxnDate = None,
        CurrencyRef = None,
        Line = Nil
      ),
      Payment(
        CustomerRef = None,
        DepositToAccountRef = None,
        PaymentRefNum = Some("p3"),
        TotalAmt = Some(200.0),
        UnappliedAmt = Some(100.0),
        ProcessPayment = None,
        domain = None,
        sparse = None,
        Id = PaymentId("p3"),
        SyncToken = None,
        MetaData = None,
        TxnDate = None,
        CurrencyRef = None,
        Line = Nil
      )
    )

   /* val payments = List(
      Payment(
        CustomerRef = None,
        DepositToAccountRef = None,
        PaymentRefNum = Some("p1"),
        TotalAmt = Some(100.0),
        UnappliedAmt = Some(2000.0),
        ProcessPayment = None,
        domain = None,
        sparse = None,
        Id = PaymentId("p1"),
        SyncToken = None,
        MetaData = None,
        TxnDate = None,
        CurrencyRef = None,
        Line = Nil
      ),
      Payment(
        CustomerRef = None,
        DepositToAccountRef = None,
        PaymentRefNum = Some("p2"),
        TotalAmt = Some(50.0),
        UnappliedAmt = Some(2240.0),
        ProcessPayment = None,
        domain = None,
        sparse = None,
        Id = PaymentId("p2"),
        SyncToken = None,
        MetaData = None,
        TxnDate = None,
        CurrencyRef = None,
        Line = Nil
      ),
      Payment(
        CustomerRef = None,
        DepositToAccountRef = None,
        PaymentRefNum = Some("p3"),
        TotalAmt = Some(200.0),
        UnappliedAmt = Some(760.0),
        ProcessPayment = None,
        domain = None,
        sparse = None,
        Id = PaymentId("p3"),
        SyncToken = None,
        MetaData = None,
        TxnDate = None,
        CurrencyRef = None,
        Line = Nil
      ),
      Payment(
        CustomerRef = None,
        DepositToAccountRef = None,
        PaymentRefNum = Some("p4"),
        TotalAmt = Some(200.0),
        UnappliedAmt = Some(3000.0),
        ProcessPayment = None,
        domain = None,
        sparse = None,
        Id = PaymentId("p4"),
        SyncToken = None,
        MetaData = None,
        TxnDate = None,
        CurrencyRef = None,
        Line = Nil
      ),
      Payment(
        CustomerRef = None,
        DepositToAccountRef = None,
        PaymentRefNum = Some("p5"),
        TotalAmt = Some(200.0),
        UnappliedAmt = Some(3000.0),
        ProcessPayment = None,
        domain = None,
        sparse = None,
        Id = PaymentId("p5"),
        SyncToken = None,
        MetaData = None,
        TxnDate = None,
        CurrencyRef = None,
        Line = Nil
      ),
      Payment(
        CustomerRef = None,
        DepositToAccountRef = None,
        PaymentRefNum = Some("p6"),
        TotalAmt = Some(200.0),
        UnappliedAmt = Some(4100.0),
        ProcessPayment = None,
        domain = None,
        sparse = None,
        Id = PaymentId("p6"),
        SyncToken = None,
        MetaData = None,
        TxnDate = None,
        CurrencyRef = None,
        Line = Nil
      ),
      Payment(
        CustomerRef = None,
        DepositToAccountRef = None,
        PaymentRefNum = Some("p3"),
        TotalAmt = Some(200.0),
        UnappliedAmt = Some(1500.0),
        ProcessPayment = None,
        domain = None,
        sparse = None,
        Id = PaymentId("p7"),
        SyncToken = None,
        MetaData = None,
        TxnDate = None,
        CurrencyRef = None,
        Line = Nil
      ),
      Payment(
        CustomerRef = None,
        DepositToAccountRef = None,
        PaymentRefNum = Some("p3"),
        TotalAmt = Some(200.0),
        UnappliedAmt = Some(2000.0),
        ProcessPayment = None,
        domain = None,
        sparse = None,
        Id = PaymentId("p8"),
        SyncToken = None,
        MetaData = None,
        TxnDate = None,
        CurrencyRef = None,
        Line = Nil
      ),
      Payment(
        CustomerRef = None,
        DepositToAccountRef = None,
        PaymentRefNum = Some("p3"),
        TotalAmt = Some(200.0),
        UnappliedAmt = Some(1500.0),
        ProcessPayment = None,
        domain = None,
        sparse = None,
        Id = PaymentId("p9"),
        SyncToken = None,
        MetaData = None,
        TxnDate = None,
        CurrencyRef = None,
        Line = Nil
      ),
      Payment(
        CustomerRef = None,
        DepositToAccountRef = None,
        PaymentRefNum = Some("p3"),
        TotalAmt = Some(200.0),
        UnappliedAmt = Some(1000.0),
        ProcessPayment = None,
        domain = None,
        sparse = None,
        Id = PaymentId("p10"),
        SyncToken = None,
        MetaData = None,
        TxnDate = None,
        CurrencyRef = None,
        Line = Nil
      ),
      Payment(
        CustomerRef = None,
        DepositToAccountRef = None,
        PaymentRefNum = Some("p3"),
        TotalAmt = Some(200.0),
        UnappliedAmt = Some(1500.0),
        ProcessPayment = None,
        domain = None,
        sparse = None,
        Id = PaymentId("p11"),
        SyncToken = None,
        MetaData = None,
        TxnDate = None,
        CurrencyRef = None,
        Line = Nil
      ),
      Payment(
        CustomerRef = None,
        DepositToAccountRef = None,
        PaymentRefNum = Some("p3"),
        TotalAmt = Some(200.0),
        UnappliedAmt = Some(1500.0),
        ProcessPayment = None,
        domain = None,
        sparse = None,
        Id = PaymentId("p12"),
        SyncToken = None,
        MetaData = None,
        TxnDate = None,
        CurrencyRef = None,
        Line = Nil
      ),
      Payment(
        CustomerRef = None,
        DepositToAccountRef = None,
        PaymentRefNum = Some("p3"),
        TotalAmt = Some(200.0),
        UnappliedAmt = Some(1000.0),
        ProcessPayment = None,
        domain = None,
        sparse = None,
        Id = PaymentId("p13"),
        SyncToken = None,
        MetaData = None,
        TxnDate = None,
        CurrencyRef = None,
        Line = Nil
      ),
      Payment(
        CustomerRef = None,
        DepositToAccountRef = None,
        PaymentRefNum = Some("p3"),
        TotalAmt = Some(200.0),
        UnappliedAmt = Some(500.0),
        ProcessPayment = None,
        domain = None,
        sparse = None,
        Id = PaymentId("p14"),
        SyncToken = None,
        MetaData = None,
        TxnDate = None,
        CurrencyRef = None,
        Line = Nil
      ),
      Payment(
        CustomerRef = None,
        DepositToAccountRef = None,
        PaymentRefNum = Some("p3"),
        TotalAmt = Some(200.0),
        UnappliedAmt = Some(500.0),
        ProcessPayment = None,
        domain = None,
        sparse = None,
        Id = PaymentId("p15"),
        SyncToken = None,
        MetaData = None,
        TxnDate = None,
        CurrencyRef = None,
        Line = Nil
      ),
      Payment(
        CustomerRef = None,
        DepositToAccountRef = None,
        PaymentRefNum = Some("p3"),
        TotalAmt = Some(200.0),
        UnappliedAmt = Some(1300.0),
        ProcessPayment = None,
        domain = None,
        sparse = None,
        Id = PaymentId("p16"),
        SyncToken = None,
        MetaData = None,
        TxnDate = None,
        CurrencyRef = None,
        Line = Nil
      ),
      Payment(
        CustomerRef = None,
        DepositToAccountRef = None,
        PaymentRefNum = Some("p3"),
        TotalAmt = Some(200.0),
        UnappliedAmt = Some(1300.0),
        ProcessPayment = None,
        domain = None,
        sparse = None,
        Id = PaymentId("p17"),
        SyncToken = None,
        MetaData = None,
        TxnDate = None,
        CurrencyRef = None,
        Line = Nil
      ),
      Payment(
        CustomerRef = None,
        DepositToAccountRef = None,
        PaymentRefNum = Some("p3"),
        TotalAmt = Some(200.0),
        UnappliedAmt = Some(400.0),
        ProcessPayment = None,
        domain = None,
        sparse = None,
        Id = PaymentId("p18"),
        SyncToken = None,
        MetaData = None,
        TxnDate = None,
        CurrencyRef = None,
        Line = Nil
      ),
      Payment(
        CustomerRef = None,
        DepositToAccountRef = None,
        PaymentRefNum = Some("p3"),
        TotalAmt = Some(200.0),
        UnappliedAmt = Some(2500.0),
        ProcessPayment = None,
        domain = None,
        sparse = None,
        Id = PaymentId("p19"),
        SyncToken = None,
        MetaData = None,
        TxnDate = None,
        CurrencyRef = None,
        Line = Nil
      )
    )*/

    val invoices = List(
      /*Invoice(
        SyncToken = None,
        Id = Some(InvoiceId("i1")),
        DocNumber = DocNumber("i1"),
        Line = Nil,
        TxnTaxDetail = TxnTaxDetail(""),
        CustomerRef = CustomerRef("C1"),
        DueDate = None,
        BillEmail = None,
        TxnDate = None,
        Balance = Some(19400.0)
      ),*/
            Invoice(
        SyncToken = None,
        Id = Some(InvoiceId("i1")),
        DocNumber = DocNumber("i1"),
        Line = Nil,
        TxnTaxDetail = TxnTaxDetail(""),
        CustomerRef = CustomerRef("C1"),
        DueDate = None,
        BillEmail = None,
        TxnDate = None,
        Balance = Some(80.0)
      ),
      Invoice(
        SyncToken = None,
        Id = Some(InvoiceId("i2")),
        DocNumber = DocNumber("i2"),
        Line = Nil,
        TxnTaxDetail = TxnTaxDetail(""),
        CustomerRef = CustomerRef("C1"),
        DueDate = None,
        BillEmail = None,
        TxnDate = None,
        Balance = Some(120.0)
      ),
      Invoice(
        SyncToken = None,
        Id = Some(InvoiceId("i3")),
        DocNumber = DocNumber("i3"),
        Line = Nil,
        TxnTaxDetail = TxnTaxDetail(""),
        CustomerRef = CustomerRef("C2"),
        DueDate = None,
        BillEmail = None,
        TxnDate = None,
        Balance = Some(150.0)
      )
    )

    println(payments.map(_.UnappliedAmt.getOrElse("")).mkString(", "))
    // Apply the two-pass payment logic
    val (finalInvoices, leftoverPayments, usageMap) =
      applyPayments(payments, invoices)

    // Example: Dump results
    Logger.info("=== Usage Map ===")
    usageMap.foreach { case (invId, usageList) =>
      val usageStr = usageList.map { case (pid, amt) => pid + "(" + amt + ")" }.mkString(", ")
      Logger.info(invId + s" -> total applied payments: ${usageList.map(_._2).sum} Payments used:" + usageStr)
    }

    if (leftoverPayments.nonEmpty) {
      Logger.info("=== Leftover Payments ===")
      leftoverPayments.foreach { p =>
        Logger.info(p.Id.value + " => " + p.UnappliedAmt.getOrElse(0.0))
      }
    }

    Logger.info("=== Final Invoice States ===")
    finalInvoices.foreach { i =>
      val invId = i.Id.map(_.value).getOrElse("NO_ID")
      Logger.info(invId + " => " + i.Balance.getOrElse(0.0))
    }

    val maybePayments = findSubsetSum(payments, invoices.flatMap(_.Balance.toList).head)
    println("invoice satisfied with payments " + maybePayments + s"total: ${maybePayments.toList.flatMap(_.flatMap(_.UnappliedAmt.toList)).sum} ")
  }
}


