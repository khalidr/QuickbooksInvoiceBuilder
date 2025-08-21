package com.jcube.quickbooks.services

import cats.effect.kernel.Async
import cats.implicits.{catsSyntaxApplicativeErrorId, catsSyntaxApplicativeId, catsSyntaxFlatMapOps, catsSyntaxOptionId, toFlatMapOps, toFunctorOps, toTraverseOps}
import cats.{MonadThrow, Parallel}
import com.jcube.quickbooks.model.GeneralError
import com.jcube.quickbooks.model.audit.DetailType.DISCOUNT
import com.jcube.quickbooks.model.audit.What.AuditId
import com.jcube.quickbooks.model.audit.{AuditRecord, Line}
import com.jcube.quickbooks.model.online.{CustomerRef, Invoice, InvoiceAndPayments, InvoiceWithAuditId, InvoiceWithUnappliedAndAuditPayments, Payment}
import com.jcube.quickbooks.syntax.traversableSyntax
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger

import java.time.LocalDateTime
import java.time.temporal.ChronoUnit
import scala.annotation.tailrec

/**
 * Find payments for each reduction in the openBalance for each AccountReceivable line in the audit records
 */
trait UnappliedPaymentsProvider[F[_]] {
  //def apply(auditRecords: List[AuditRecord], invoice: Invoice): F[List[Payment]]

  def findUnappliedPaymentsByInvoiceBalance(invoices: List[InvoiceWithAuditId]): F[List[InvoiceAndPayments]]

  def findUnappliedPaymentsByAuditRecord(invoices: List[InvoiceWithAuditId]): F[List[InvoiceWithUnappliedAndAuditPayments]]
}

// todo maybe we can bybass the caluclation of balance deltas and just see if there is an unapplied payment for this outstanding balance
/*
1. find unapplied payments with the exact amount as the total outstanding balance
2.calculate the change(s) in the balance of the audit records and find the unapplied payments with the same amount
3. find payments starting at the transaction date which add up to the balance
 */
object UnappliedPaymentsProvider {
  case class PotentialPayment(id: AuditId, amount: Double, date: LocalDateTime) // potential payment detected from audit records

  // auditRecords are for a specific auditId
  def apply[F[_]: Async : MonadThrow: Parallel ](paymentService: PaymentService[F],
                                      auditRecords: Map[AuditId, List[AuditRecord]]): UnappliedPaymentsProvider[F] = new UnappliedPaymentsProvider[F] {
    private val logger = Slf4jLogger.getLogger
    override def findUnappliedPaymentsByInvoiceBalance(invoices: List[InvoiceWithAuditId]): F[List[InvoiceAndPayments]] = detectUnappliedPaymentsForInvoicesUsingInvoiceBalance(invoices, paymentService, logger)

    override def findUnappliedPaymentsByAuditRecord(invoices: List[InvoiceWithAuditId]): F[List[InvoiceWithUnappliedAndAuditPayments]] = {
      val allUnappliedPaymentsMapF: F[Map[CustomerRef, List[Payment]]] = customerUnappliedPayments(invoices.flatMap(_.invoice))

    /*  allUnappliedPaymentsMapF.flatMap { allUnnappliedPaymentsMap =>

        invoices.foldLeft(allUnnappliedPaymentsMap, List.empty[InvoiceWithUnappliedAndAuditPayments]) {
          case ((remainingUnappliedPaymentMap, processInvoiceWithPayments), InvoiceWithAuditId(maybeInvoice, auditId)) =>
            def updatedUnappliedPaymentsMap(invoiceWithUnappliedAndAuditPayments: Option[InvoiceWithUnappliedAndAuditPayments]) = {
              invoiceWithUnappliedAndAuditPayments match {
                case Some(InvoiceWithUnappliedAndAuditPayments(invoice, usedUnappliedPayments, _)) =>
                  val unusedPayments = remainingUnappliedPaymentMap(invoice.CustomerRef) diff usedUnappliedPayments
                  remainingUnappliedPaymentMap.updated(invoice.CustomerRef, unusedPayments)
                case None => remainingUnappliedPaymentMap
              }
            }

              val x= for {
                maybeInvoiceWithPayments <- maybeInvoice.map { invoice =>
                  findUnappliedPaymentsForInvoiceByAuditRecord(auditRecords.getOrElse(auditId, List.empty), remainingUnappliedPaymentMap, invoice).map {
                    case (unappliedPayments, auditPayments) => InvoiceWithUnappliedAndAuditPayments(invoice, unappliedPayments, auditPayments)
                  }
                }.sequence
                updatedMap = updatedUnappliedPaymentsMap(maybeInvoiceWithPayments)
                accumulatedResult = updatedMap -> (processInvoiceWithPayments ++ maybeInvoiceWithPayments.toList)
              } yield accumulatedResult

        }
        ???
      }*/


      val resultF: F[(Map[CustomerRef, List[Payment]], List[InvoiceWithUnappliedAndAuditPayments])] =
        allUnappliedPaymentsMapF.flatMap { allUnappliedPaymentsMap =>
          invoices.foldLeft((allUnappliedPaymentsMap, List.empty[InvoiceWithUnappliedAndAuditPayments]).pure[F]) {
            case (accF, InvoiceWithAuditId(maybeInvoice, auditId)) =>
              accF.flatMap { case (remainingUnappliedPaymentMap, processedInvoices) =>
                val maybeInvoiceWithPaymentsF = maybeInvoice.map { invoice =>
                  findUnappliedPaymentsForInvoiceByAuditRecord(
                    auditRecords.getOrElse(auditId, List.empty),
                    remainingUnappliedPaymentMap,
                    invoice
                  ).map {
                    case (unappliedPayments, auditPayments) =>
                      InvoiceWithUnappliedAndAuditPayments(invoice, unappliedPayments, auditPayments, auditId)
                  }
                }.sequence

                maybeInvoiceWithPaymentsF.map { maybeInvoiceWithPayments =>
                  val updatedUnappliedPaymentsMap = maybeInvoiceWithPayments match {
                    case Some(InvoiceWithUnappliedAndAuditPayments(invoice, usedUnappliedPayments, _, _)) =>
                      val unusedPayments = remainingUnappliedPaymentMap(invoice.CustomerRef) diff usedUnappliedPayments
                      remainingUnappliedPaymentMap.updated(invoice.CustomerRef, unusedPayments)
                    case None => remainingUnappliedPaymentMap
                  }
                  (updatedUnappliedPaymentsMap, processedInvoices ++ maybeInvoiceWithPayments.toList)
                }
              }
          }
        }
      resultF.map(_._2)

/*     invoices.foldLeft(allUnappliedPaymentsMapF.map(_ -> List.empty[InvoiceWithUnappliedAndAuditPayments])) {
        case (result, InvoiceWithAuditId(maybeInvoice, auditId)) =>
          val remainingUnappliedPaymentsMapF = result.map(_._1)

          def updatedUnappliedPaymentsMap(invoiceWithUnappliedAndAuditPayments: Option[InvoiceWithUnappliedAndAuditPayments]) =
            for {
              remainingUnappliedPaymentMap <- remainingUnappliedPaymentsMapF
              updated = invoiceWithUnappliedAndAuditPayments match {
                case Some(InvoiceWithUnappliedAndAuditPayments(invoice, usedUnappliedPayments, _)) =>
                  val unusedPayments = remainingUnappliedPaymentMap(invoice.CustomerRef) diff usedUnappliedPayments
                  remainingUnappliedPaymentMap.updated(invoice.CustomerRef, unusedPayments)
                case None => remainingUnappliedPaymentMap
              }
            } yield updated

          for {
            maybeInvoiceWithPayments <- maybeInvoice.map { invoice =>
              findUnappliedPaymentsForInvoiceByAuditRecord(auditRecords.getOrElse(auditId, List.empty), remainingUnappliedPaymentsMapF, invoice).map {
                case (unappliedPayments, auditPayments) => InvoiceWithUnappliedAndAuditPayments(invoice, unappliedPayments, auditPayments)
              }
            }.sequence
            updatedMap <- updatedUnappliedPaymentsMap(maybeInvoiceWithPayments)
            accumulatedResult <- result.map{ case (_, processInvoiceWithPayments) => updatedMap -> (processInvoiceWithPayments ++ maybeInvoiceWithPayments.toList) }
          } yield accumulatedResult

      }.map(_._2)*/
    }

    private def findUnappliedPaymentsForInvoiceByAuditRecord(auditRecords: List[AuditRecord], unappliedPaymentsMap: Map[CustomerRef, List[Payment]], invoice: Invoice): F[(List[Payment], List[PotentialPayment])] = {
      for {
        // Get the invoice to check the balance
        invoiceDate <- invoice.TxnDate.map(_.pure[F]).getOrElse(GeneralError(s"TxnDate for ${invoice.Id} was empty").raiseError)
        unappliedPayments = unappliedPaymentsMap.getOrElse(invoice.CustomerRef, List.empty).filter(_.TxnDate.exists(_.isAfter(invoiceDate.minusDays(2)))) // again, allow a two-day window to catch payments
        paymentsAndPotentialPayments <- {
          val potentialPayments = detectPaymentsFromAuditBalanceReductions(auditRecords)
          logger.info(s"Matched ${potentialPayments.size} potential for invoice ${invoice.Id.getOrElse("unknown")}. Potential payments: $potentialPayments ") >> (matchAuditPaymentsWithUnapplied(potentialPayments, unappliedPayments) -> potentialPayments).pure
        }
      } yield paymentsAndPotentialPayments
    }

    /**
     * Retrieves unapplied payments for each customer based on the earliest invoice transaction date.
     *
     * For each customer, finds the earliest invoice date and queries for unapplied payments
     * within a two-day window before that date. Returns a map of CustomerRef to a list of unapplied payments.
     *
     * @param invoices List of invoices to process.
     * @return F\[Map\[CustomerRef, List\[Payment\]\]\] mapping each customer to their unapplied payments.
     */
    private def customerUnappliedPayments(invoices: List[Invoice]): F[Map[CustomerRef, List[Payment]]] = {
      val customerAndEarliestInvoiceDateMap = invoices.groupBy(_.CustomerRef).map { case (customerRef, invoices) =>
        val maybeDate = invoices.flatMap(_.TxnDate.toList).minOption
        customerRef -> maybeDate
      }.toList

      customerAndEarliestInvoiceDateMap.traverse {
        case (customerRef, Some(txnDate)) =>
          paymentService.query(txnDate.minusDays(2), customerRef) // allow a two-day window to catch payments
            .map(response => customerRef -> response.QueryResponse.toList.flatMap(_.Payment.filter(_.UnappliedAmt.exists(_ > 0.0))).distinctBy(_.Id))
            .map(_.some)
        case (_, None) => Option.empty[(CustomerRef, List[Payment])].pure
      }.map(_.flatten.toMap)
    }
  }

  // Filter payments using audit records
  // AuditREcords are sorted by createdDate
  def detectPaymentsFromAuditBalanceReductions(auditRecords: List[AuditRecord]): List[PotentialPayment] = {
    // Sort auditRecords by createdDate (if not pre-sorted)

    val sortedRecords = auditRecords.sortBy(record => record.when.createdDate.toInstant)

    // Process auditRecords with foldLeft to detect payments
    sortedRecords.foldLeft((List.empty[PotentialPayment],Option.empty[Double], Option.empty[Double], Set.empty[Line])) {
      case ((acc, prevBal,lastReductionBal, appliedDiscounts), record) =>

        val transaction = record.what.entity.TRANSACTION
        val balance = transaction.map(_.balance)
        val auditDateTime = record.what.entity.AUDIT_DATE_TIME
        val currentDiscountLines = record.what.entity.TRANSACTION.toList.flatMap(_.lines.filter(_.detailType.contains(DISCOUNT))).toSet
        //val updatedDiscounts: Set[DiscountLine] = allDiscountLines ++ discountLines

        // Detect payment by balance decrease
        val potentialPayments = (prevBal, balance) match {
          case (Some(prev), Some(curr)) if curr < prev =>

            val paymentAmount = prev - curr

            val totalDiscount = currentDiscountLines.flatMap(_.homeAmount).sum
            // Check if the payment amount is not just due to discount
            // A payment is considered a discount if it is equal to the total discount and the discount found in this audit record has not been applied yet
            val paymentIsDiscount = appliedDiscounts.intersect(currentDiscountLines).isEmpty && totalDiscount == paymentAmount

            if (!paymentIsDiscount) {
              // Create an AuditPayment and add it to the accumulator
              PotentialPayment(record.what.id, paymentAmount, auditDateTime) :: acc
            } else {
              acc // Reduction due to discount, not payment
            }
          case _ => acc
        }

        // Update prevBal: reset on increase or new balance
        val (newPrevBal, newLastReductionBal) = (prevBal, balance, lastReductionBal) match {
          case (Some(prev), Some(curr), _) if curr < prev =>
            // Reduction: update both
            (Some(curr), Some(curr))
          case (Some(prev), Some(curr), _) if curr >= prev =>
            // Increase: update prevBal, keep lastReductionBal
            (Some(curr), lastReductionBal)
          case (_, Some(curr), _) =>
            // New balance: update both
            (Some(curr), Some(curr))
          case _ =>
            (prevBal, lastReductionBal)
        }

        (potentialPayments, newPrevBal, newLastReductionBal, appliedDiscounts ++ currentDiscountLines)

    }._1.reverse // Reverse to maintain chronological order
  }

  def matchAuditPaymentsWithUnapplied(
                                               potentialPayments: List[PotentialPayment],
                                               allUnappliedPayments: List[Payment]
  ): List[Payment] = {
    // Match potential payments with unapplied payments
    // Filter customerUnappliedPayments to include only those matching detected payments
    potentialPayments.foldLeft((allUnappliedPayments, List.empty[Payment])) {
      case ((remaining, acc), detected) =>
        val detectedBigDecimal = BigDecimal(detected.amount)
        val roundedDetectedAmount =
          if (detectedBigDecimal.scale > 2) detectedBigDecimal.setScale(2, BigDecimal.RoundingMode.HALF_UP).toDouble
          else detected.amount

        remaining.find { unappliedPayment =>
          unappliedPayment.UnappliedAmt.contains(roundedDetectedAmount) &&
            unappliedPayment.MetaData.map(_.CreateTime).exists { date =>
              val paymentDate = date.toLocalDateTime.truncatedTo(ChronoUnit.MINUTES)
              val auditDate = detected.date.truncatedTo(ChronoUnit.MINUTES)
              paymentDate == auditDate || (auditDate.isAfter(paymentDate) && paymentDate.isBefore(auditDate.plusMinutes(1)))
            }
        } match {
          case Some(matched) =>
            (remaining.filterNot(_.Id == matched.Id), acc :+ matched)
          case None =>
            (remaining, acc)
        }
    }._2
  }

  private def detectUnappliedPaymentsForInvoicesUsingInvoiceBalance[F[_]: Async : Parallel](invoicesWithAuditId: List[InvoiceWithAuditId], paymentService: PaymentService[F], logger: Logger[F]): F[List[InvoiceAndPayments]] = {
    val invoices = invoicesWithAuditId.flatMap(_.invoice)
    val invoicesByCustomer = invoices.groupBy(_.CustomerRef)

    val customerAndEarliestInvoiceDateMap = invoicesByCustomer.map { case (customerRef, invoices) =>
      val option = invoices.flatMap(_.TxnDate.toList).sorted.headOption
      customerRef -> option
    }.toList

    val customerPaymentsMapF =
      customerAndEarliestInvoiceDateMap.safeParTraverse(3) {
        case (customerRef, Some(txnDate)) =>
          paymentService.query(txnDate, customerRef)
            .map(response => customerRef -> response.QueryResponse.toList.flatMap(_.Payment.filter(payment => payment.UnappliedAmt.exists(_ > 0.0)))).map(_.some)
        case (_, None) => Option.empty[(CustomerRef, List[Payment])].pure
      }.map(_.flatten.toMap)

    customerPaymentsMapF.flatMap { unappliedPaymentsMap =>
      invoicesByCustomer.toList.traverse {
        case (customerRef, invoices) =>
          for {
            unappliedPayments <- unappliedPaymentsMap(customerRef).pure
            invoicesWithFullPayments = matchInvoicesWithPaymentSubsets(unappliedPayments, invoices).filter(_.payments.nonEmpty)
            _ <- logger.debug(s"${invoicesWithFullPayments.map(x => "subset matching: invoice: " + x.invoice.Id + ", balance: " + x.invoice.Balance + " total payments:" + x.payments.map(_.UnappliedAmt.getOrElse(0.0)).sum).mkString("\n")}")
            outstandingInvoices = invoicesWithFullPayments.filterNot(_.balancePaidInFull).map(_.invoice)
            remainingPayments = unappliedPayments.filterNot(invoicesWithFullPayments.flatMap(_.payments).contains)
            (_, _, usageMap) = applyPayments(payments = remainingPayments, invoices = outstandingInvoices)
            invoicesWithPartialPayments = usageMap.flatMap { case (invId, payments) =>
              val invoice = invoices.find(_.Id.exists(_.value == invId))
              val paymentList = payments.flatMap { case (pid, _) =>
                unappliedPayments.find(_.Id.value == pid)
              }
              invoice.toList.map(InvoiceAndPayments(_, paymentList))
            }
            _ <- logger.debug(s"Partial payments applied: ${invoicesWithPartialPayments.map(x => s"invoice: ${x.invoice.Id}, balance: ${x.invoice.Balance}, total payments: ${x.payments.map(_.UnappliedAmt.getOrElse(0.0)).sum} ")}")
          } yield {

            val invoiceAndPaymentList = invoicesWithFullPayments ++ invoicesWithPartialPayments

            // fill in with those invoices not paid
            val invoicesWithNoPayments = invoices.diff(invoiceAndPaymentList.map(_.invoice)).map(invoice => InvoiceAndPayments(invoice, List.empty))

            invoiceAndPaymentList ++ invoicesWithNoPayments
          }
      }.map(_.flatten)
    }
  }

  /**
   * Associates a subset of unapplied payments with each invoice, attempting to find payments
   * that sum exactly to the invoice's required balance using a recursive approach.
   *
   * @param unappliedPayments The list of unapplied payments to be considered.
   * @param invoices          The list of invoices to which payments need to be matched.
   * @return A list of `InvoicesAndPayments`, where each invoice is associated
   *         with a subset of payments that match its required balance.
   *
   *         This method:
   *         - Iterates over each invoice in order.
   *         - For each invoice, finds a subset of unapplied payments whose sum matches the required balance using the `findSubsetSum` method.
   *         - Removes the used subset of payments from the remaining unapplied payments.
   *         - Associates the matched payments with the invoice and continues recursively to process the remaining invoices.
   */
  private def matchInvoicesWithPaymentSubsets(unappliedPayments: List[Payment], invoices: List[Invoice]): List[InvoiceAndPayments] = {
    @tailrec
    def loop(invoices: List[Invoice], remainingPayments: List[Payment], invoicesAndPayments: List[InvoiceAndPayments]): List[InvoiceAndPayments] = {
      invoices match {
        case Nil => invoicesAndPayments
        case head :: remainingInvoices =>
          val subsetSumPayments = {
            val paymentsOnOrAfterInvoiceDate =
              for {
                payment <- remainingPayments
                paymentDate <- payment.TxnDate
                invoiceDate <- head.TxnDate
                if paymentDate.isAfter(invoiceDate) || paymentDate.isEqual(invoiceDate)
              } yield payment
            findSubsetSum(paymentsOnOrAfterInvoiceDate, head)
          }

          loop(remainingInvoices, remainingPayments.filterNot(subsetSumPayments.contains), invoicesAndPayments :+ InvoiceAndPayments(head, subsetSumPayments))
      }
    }

    loop(invoices, unappliedPayments, List.empty)
  }

  /** Records how much of a particular Payment was applied to an Invoice.
   *   - `paymentId`: The ID of the Payment
   *   - `amountUsed`: How much of UnappliedAmt was applied
   */
  type PaymentUsage = (String, Double)

  /**
   * Applies payments to invoices in **two passes**, with the rule:
   * 1) For each invoice, in chronological order:
   * (a) Try to find a payment with `UnappliedAmt == invoice.Balance` (exact match).
   * (b) If no exact match, apply (and remove) any smaller-or-equal payments, skipping larger ones.
   * 2) If leftover payments and unpaid invoices remain after two passes, log a warning.
   * 3) Return (updatedInvoices, leftoverPayments, usageMap), where usageMap is invoiceId -> list of (PaymentId, amountUsed).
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
    /*    if (unpaid.nonEmpty && pass2Leftover.nonEmpty) {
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
        }*/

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
   * 1) Attempting exact match (Payment.UnappliedAmt == Invoice.Balance).
   * 2) If no exact match, skip-larger logic: apply payments that are <= the invoice’s needed balance.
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
        val usedAmount = exactPayment.UnappliedAmt.getOrElse(0.0)
        val updatedInv = invoice.copy(Balance = Some(0.0)) // fully paid
        val usage = List((exactPayment.Id.value, usedAmount))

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
   *     Recursively process leftover list in order.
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
      val amt = head.UnappliedAmt.getOrElse(0.0)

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
   * @return an Option containing one valid subset (of Payment objects) if it exists, otherwise None
   */
  def findSubsetSum(payments: List[Payment], targetInvoice: Invoice): List[Payment] = {

    /**
     * A helper backtracking function.
     *
     * @param remainingPayments the remaining payments to consider
     * @param currentSum        the sum of the selected payments so far
     * @param currentSubset     the selected subset of payments so far
     */
    def backtrack(
                   remainingPayments: List[Payment],
                   currentSum: Double,
                   currentSubset: List[Payment],
                   target: Double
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
        next :: currentSubset,
        target
      ) match {
        case Some(foundSubset) =>
          // If we found a valid subset, return it
          Some(foundSubset)
        case None =>
          // 2. Otherwise, try skipping `next`
          backtrack(
            remainingPayments.tail,
            currentSum,
            currentSubset,
            target
          )
      }
    }

    // Start backtracking with empty subset and zero sum
    targetInvoice.Balance.map(balance => backtrack(payments, 0.0, Nil, balance).toList.flatMap(_.reverse)).getOrElse(List.empty)
  }

}

/**
 * `UnappliedPaymentMatcherInterpreter` is responsible for matching unapplied payments to invoices
 * based on a set of business rules and logic. It implements the functionality defined in the
 * `UnappliedPaymentsProvider` trait.
 *
 * This class primarily handles:
 * - Applying payments to invoices with exact matches based on a skip-larger logic.
 * - Retrieving unapplied payments for a collection of invoices.
 * - Using efficient recursive techniques to identify subsets of payments that satisfy invoice balances.
 *
 * @param logger A logging instance used to output warnings and other information during payment application processes.
 */
//class UnappliedPaymentMatcherInterpreter[F[_] : Async : Parallel](
//                                                                   paymentService: PaymentService[F]
//                                                                 ) extends UnappliedPaymentsProvider[F] {
//  val logger: Logger[F] = Slf4jLogger.getLogger[F]
//
//  //  override def apply(auditRecords: List[AuditRecord], invoice: Invoice): F[List[Payment]] = ???//AuditRecordAwareUnappliedPaymentsProvider(paymentService).apply(auditRecords, invoice)
//
//  override def findUnappliedPaymentsByInvoiceBalance(invoicesWithAuditId: List[InvoiceWithAuditId]): F[List[InvoiceAndPayments]] = {
//    val invoices = invoicesWithAuditId.flatMap(_.invoice)
//    val invoicesByCustomer = invoices.groupBy(_.CustomerRef)
//
//    val customerAndEarliestInvoiceDateMap = invoicesByCustomer.map { case (customerRef, invoices) =>
//      val option = invoices.flatMap(_.TxnDate.toList).sorted.headOption
//      customerRef -> option
//    }.toList
//
//    val customerPaymentsMapF =
//      customerAndEarliestInvoiceDateMap.safeParTraverse(3) {
//        case (customerRef, Some(txnDate)) =>
//          paymentService.query(txnDate, customerRef)
//            .map(response => customerRef -> response.QueryResponse.toList.flatMap(_.Payment.filter(payment => payment.UnappliedAmt.exists(_ > 0.0)))).map(_.some)
//        case (_, None) => Option.empty[(CustomerRef, List[Payment])].pure
//      }.map(_.flatten.toMap)
//
//    customerPaymentsMapF.flatMap { unappliedPaymentsMap =>
//      invoicesByCustomer.toList.traverse {
//        case (customerRef, invoices) =>
//          for {
//            unappliedPayments <- unappliedPaymentsMap(customerRef).pure
//            invoicesWithFullPayments = matchInvoicesWithPaymentSubsets(unappliedPayments, invoices).filter(_.payments.nonEmpty)
//            _ <- logger.debug(s"${invoicesWithFullPayments.map(x => "subset matching: invoice: " + x.invoice.Id + ", balance: " + x.invoice.Balance + " total payments:" + x.payments.map(_.UnappliedAmt.getOrElse(0.0)).sum).mkString("\n")}")
//            outstandingInvoices = invoicesWithFullPayments.filterNot(_.balancePaidInFull).map(_.invoice)
//            remainingPayments = unappliedPayments.filterNot(invoicesWithFullPayments.flatMap(_.payments).contains)
//            (_, _, usageMap) = applyPayments(payments = remainingPayments, invoices = outstandingInvoices)
//            invoicesWithPartialPayments = usageMap.flatMap { case (invId, payments) =>
//              val invoice = invoices.find(_.Id.exists(_.value == invId))
//              val paymentList = payments.flatMap { case (pid, _) =>
//                unappliedPayments.find(_.Id.value == pid)
//              }
//              invoice.toList.map(InvoiceAndPayments(_, paymentList))
//            }
//            _ <- logger.debug(s"Partial payments applied: ${invoicesWithPartialPayments.map(x => s"invoice: ${x.invoice.Id}, balance: ${x.invoice.Balance}, total payments: ${x.payments.map(_.UnappliedAmt.getOrElse(0.0)).sum} ")}")
//          } yield {
//
//            invoicesWithFullPayments ++ invoicesWithPartialPayments
//          }
//      }.map(_.flatten)
//    }
//
//  }
//
//  /**
//   * Associates a subset of unapplied payments with each invoice, attempting to find payments
//   * that sum exactly to the invoice's required balance using a recursive approach.
//   *
//   * @param unappliedPayments The list of unapplied payments to be considered.
//   * @param invoices          The list of invoices to which payments need to be matched.
//   * @return A list of `InvoicesAndPayments`, where each invoice is associated
//   *         with a subset of payments that match its required balance.
//   *
//   *         This method:
//   *         - Iterates over each invoice in order.
//   *         - For each invoice, finds a subset of unapplied payments whose sum matches the required balance using the `findSubsetSum` method.
//   *         - Removes the used subset of payments from the remaining unapplied payments.
//   *         - Associates the matched payments with the invoice and continues recursively to process the remaining invoices.
//   */
//  private def matchInvoicesWithPaymentSubsets(unappliedPayments: List[Payment], invoices: List[Invoice]): List[InvoiceAndPayments] = {
//    @tailrec
//    def loop(invoices: List[Invoice], remainingPayments: List[Payment], invoicesAndPayments: List[InvoiceAndPayments]): List[InvoiceAndPayments] = {
//      invoices match {
//        case Nil => invoicesAndPayments
//        case head :: remainingInvoices =>
//          val subsetSumPayments = {
//            val paymentsOnOrAfterInvoiceDate =
//              for {
//                payment <- remainingPayments
//                paymentDate <- payment.TxnDate
//                invoiceDate <- head.TxnDate
//                if paymentDate.isAfter(invoiceDate) || paymentDate.isEqual(invoiceDate)
//              } yield payment
//            findSubsetSum(paymentsOnOrAfterInvoiceDate, head)
//          }
//
//          loop(remainingInvoices, remainingPayments.filterNot(subsetSumPayments.contains), invoicesAndPayments :+ InvoiceAndPayments(head, subsetSumPayments))
//      }
//    }
//
//    loop(invoices, unappliedPayments, List.empty)
//  }
//
//  /** Records how much of a particular Payment was applied to an Invoice.
//   *   - `paymentId`: The ID of the Payment
//   *   - `amountUsed`: How much of UnappliedAmt was applied
//   */
//  type PaymentUsage = (String, Double)
//
//  /**
//   * Applies payments to invoices in **two passes**, with the rule:
//   * 1) For each invoice, in chronological order:
//   * (a) Try to find a payment with `UnappliedAmt == invoice.Balance` (exact match).
//   * (b) If no exact match, apply (and remove) any smaller-or-equal payments, skipping larger ones.
//   * 2) If leftover payments and unpaid invoices remain after two passes, log a warning.
//   * 3) Return (updatedInvoices, leftoverPayments, usageMap), where usageMap is invoiceId -> list of (PaymentId, amountUsed).
//   */
//  def applyPayments(
//                     payments: List[Payment],
//                     invoices: List[Invoice]
//                   ): (List[Invoice], List[Payment], Map[String, List[PaymentUsage]]) = {
//
//    // Sort payments & invoices by their ID values (or some date, if you prefer)
//    // Here, we assume Payment.Id.value and Invoice.Id.map(_.value)
//    val sortedPayments = payments.sortBy(_.Id.value)
//    val sortedInvoices = invoices.sortBy(inv => inv.Id.map(_.value).getOrElse(""))
//
//    // --------
//    // Pass 1
//    // --------
//    val (pass1Invoices, pass1Leftover, usage1) =
//      applyPaymentsOnce(sortedPayments, sortedInvoices)
//
//    // --------
//    // Pass 2
//    // --------
//    val (pass2Invoices, pass2Leftover, usage2) =
//      applyPaymentsOnce(pass1Leftover, pass1Invoices)
//
//    // Combine usage from both passes
//    val combinedUsage = usage2.foldLeft(usage1) {
//      case (acc, (invoiceId, usageList2)) =>
//        val prev = acc.getOrElse(invoiceId, Nil)
//        acc.updated(invoiceId, prev ++ usageList2)
//    }
//
//    // If leftover payments remain while some invoices are still unpaid, warn
//    val unpaid = pass2Invoices.filterNot(isFullyPaid)
//    /*    if (unpaid.nonEmpty && pass2Leftover.nonEmpty) {
//          Logger.warn("After two passes, there are still open invoices and leftover payments.")
//          val leftoverIds = pass2Leftover.map(_.Id.value).mkString(", ")
//          val unpaidIds   = unpaid.flatMap(_.Id.map(_.value)).mkString(", ")
//          Logger.warn("Leftover payments: " + leftoverIds)
//          Logger.warn("Unpaid invoices: " + unpaidIds)
//        }
//
//        // Log usage results for each invoice
//        pass2Invoices.foreach { inv =>
//          val invId   = inv.Id.map(_.value).getOrElse("NO_ID")
//          val bal     = inv.Balance.getOrElse(0.0)
//          val usage   = combinedUsage.getOrElse(invId, Nil)
//          val usageStr= usage.map { case (pid, amt) => pid + "(" + amt + ")" }.mkString(", ")
//          Logger.info("Invoice " + invId + " final balance: " + bal +
//            ". Applied payments: " + usageStr)
//        }*/
//
//    (pass2Invoices, pass2Leftover, combinedUsage)
//  }
//
//  // -----------------------------------------------------------------
//  // Single Pass: applying leftover payments to each invoice in order
//  // -----------------------------------------------------------------
//  private def applyPaymentsOnce(
//                                 payments: List[Payment],
//                                 invoices: List[Invoice]
//                               ): (List[Invoice], List[Payment], Map[String, List[PaymentUsage]]) = {
//
//    // We'll fold over all invoices, carrying:
//    //   1) leftover payments
//    //   2) updated invoices
//    //   3) usage map
//    val (finalLeftover, finalInvoices, usageMap) =
//      invoices.foldLeft(
//        (payments, List.empty[Invoice], Map.empty[String, List[PaymentUsage]])
//      ) {
//        case ((currLeftover, updatedInvs, usageSoFar), invoice) =>
//          val (updInvoice, newLeftover, invoiceUsage) =
//            paySingleInvoice(invoice, currLeftover)
//
//          // Merge invoiceUsage for this invoice into usageSoFar
//          val invIdStr = invoice.Id.map(_.value).getOrElse("NO_ID")
//          val newUsageMap = usageSoFar.updated(invIdStr, invoiceUsage)
//
//          (newLeftover, updatedInvs :+ updInvoice, newUsageMap)
//      }
//
//    (finalInvoices, finalLeftover, usageMap)
//  }
//
//  /**
//   * Pay a single Invoice by:
//   * 1) Attempting exact match (Payment.UnappliedAmt == Invoice.Balance).
//   * 2) If no exact match, skip-larger logic: apply payments that are <= the invoice’s needed balance.
//   */
//  private def paySingleInvoice(
//                                invoice: Invoice,
//                                leftover: List[Payment]
//                              ): (Invoice, List[Payment], List[PaymentUsage]) = {
//
//    // If the invoice is fully paid or leftover is empty, no change
//    if (isFullyPaid(invoice) || leftover.isEmpty) {
//      (invoice, leftover, Nil)
//    } else {
//      val invoiceBal = invoice.Balance.getOrElse(0.0)
//      // 1) Look for an exact match
//      val exactIdx = leftover.indexWhere(p => p.UnappliedAmt.getOrElse(0.0) == invoiceBal)
//
//      if (exactIdx >= 0 && invoiceBal > 0) {
//        // Found a Payment with exact UnappliedAmt
//        val exactPayment = leftover(exactIdx)
//        // Apply it
//        val usedAmount = exactPayment.UnappliedAmt.getOrElse(0.0)
//        val updatedInv = invoice.copy(Balance = Some(0.0)) // fully paid
//        val usage = List((exactPayment.Id.value, usedAmount))
//
//        // Remove that payment from leftover
//        val newLeftover =
//          leftover.take(exactIdx) ++ leftover.drop(exactIdx + 1)
//
//        (updatedInv, newLeftover, usage)
//
//      } else {
//        // 2) Skip-larger logic: apply each leftover payment that is <= invoiceBal
//        val (newInvBal, finalLeftover, usage) =
//          applySkipLarger(invoiceBal, leftover)
//
//        val updatedInv = invoice.copy(Balance = Some(newInvBal))
//        (updatedInv, finalLeftover, usage)
//      }
//    }
//  }
//
//  /**
//   * Skip-larger approach:
//   *   - If Payment.UnappliedAmt <= invoiceLeft, apply fully & remove from leftover.
//   *   - Else keep it (skip for this invoice).
//   *     Recursively process leftover list in order.
//   *
//   * @param invoiceLeft Current needed balance for the invoice
//   * @param leftover    All leftover payments
//   * @return (finalInvoiceBal, finalLeftover, usageList)
//   */
//  private def applySkipLarger(
//                               invoiceLeft: Double,
//                               leftover: List[Payment]
//                             ): (Double, List[Payment], List[PaymentUsage]) = {
//
//    // If the invoice is fully satisfied or no leftover, do nothing
//    if (invoiceLeft <= 0 || leftover.isEmpty) {
//      (invoiceLeft, leftover, Nil)
//    } else {
//      val head = leftover.head
//      val tail = leftover.tail
//      val amt = head.UnappliedAmt.getOrElse(0.0)
//
//      if (amt <= 0) {
//        // Payment is zero or negative, skip it automatically
//        applySkipLarger(invoiceLeft, tail) match {
//          case (finBal, finLeft, usage) =>
//            (finBal, head :: finLeft, usage) // Keep the zero-amount payment in leftover if you want
//        }
//
//      } else if (amt <= invoiceLeft) {
//        // Apply this payment
//        val newInvLeft = invoiceLeft - amt
//        val usageEntry = (head.Id.value, amt)
//
//        // Recurse to see if we can apply more from tail
//        val (finBal, finLeft, usageTail) = applySkipLarger(newInvLeft, tail)
//        (finBal, finLeft, usageEntry :: usageTail)
//
//      } else {
//        // Payment is bigger => skip it for this invoice
//        val (finBal, finLeft, usageTail) = applySkipLarger(invoiceLeft, tail)
//        (finBal, head :: finLeft, usageTail)
//      }
//    }
//  }
//
//  /**
//   * Utility: check if an invoice is fully paid
//   */
//  private def isFullyPaid(inv: Invoice): Boolean = {
//    inv.Balance.getOrElse(0.0) <= 0
//  }
//
//  /**
//   * Attempts to find one subset of `payments` that sums exactly to `target`.
//   *
//   * @param payments the list of Payment objects
//   * @param target   the desired sum of Payment.unappliedPayment
//   * @return an Option containing one valid subset (of Payment objects) if it exists, otherwise None
//   */
//  def findSubsetSum(payments: List[Payment], targetInvoice: Invoice): List[Payment] = {
//
//    /**
//     * A helper backtracking function.
//     *
//     * @param remainingPayments the remaining payments to consider
//     * @param currentSum        the sum of the selected payments so far
//     * @param currentSubset     the selected subset of payments so far
//     */
//    def backtrack(
//                   remainingPayments: List[Payment],
//                   currentSum: Double,
//                   currentSubset: List[Payment],
//                   target: Double
//                 ): Option[List[Payment]] = {
//
//      // If we've hit the target sum exactly, return the current subset
//      if (currentSum == target) {
//        return Some(currentSubset)
//      }
//
//      // If we've run out of payments or exceeded the target sum, no valid subset on this path
//      if (remainingPayments.isEmpty || currentSum > target) {
//        return None
//      }
//
//      // Take the head of the remaining list
//      val next = remainingPayments.head
//
//      // 1. Try including `next` in the subset
//      backtrack(
//        remainingPayments.tail,
//        currentSum + next.UnappliedAmt.getOrElse(0.0),
//        next :: currentSubset,
//        target
//      ) match {
//        case Some(foundSubset) =>
//          // If we found a valid subset, return it
//          Some(foundSubset)
//        case None =>
//          // 2. Otherwise, try skipping `next`
//          backtrack(
//            remainingPayments.tail,
//            currentSum,
//            currentSubset,
//            target
//          )
//      }
//    }
//
//    // Start backtracking with empty subset and zero sum
//    targetInvoice.Balance.map(balance => backtrack(payments, 0.0, Nil, balance).toList.flatMap(_.reverse)).getOrElse(List.empty)
//  }
//
//  override def findUnappliedPaymentsByAuditRecord(invoices: List[InvoiceWithAuditId]): F[List[InvoiceWithUnappliedAndAuditPayments]] = throw new UnsupportedOperationException("findUnappliedAndPotentialPayments is not implemented in UnappliedPaymentMatcherInterpreter")
//}
