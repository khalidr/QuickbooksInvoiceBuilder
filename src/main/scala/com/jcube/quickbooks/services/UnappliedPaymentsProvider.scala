package com.jcube.quickbooks.services

import cats.Monad
import cats.implicits.toTraverseOps
import com.jcube.quickbooks.model.audit.AuditRecord
import com.jcube.quickbooks.model.audit.Line.CustomerId
import com.jcube.quickbooks.model.online.PaymentQueryKey.UnappliedAmount
import com.jcube.quickbooks.model.online.{CustomerRef, Payment, PaymentQueryKey}
import cats.implicits._
import com.jcube.quickbooks.model.audit.AuditRequest.EventType.DELETE

import java.time.{ZoneId, ZonedDateTime}
import scala.annotation.tailrec

/**
 * Find payments for each reduction in the openBalance for each AccountReceivable line in the audit records
 */
trait UnappliedPaymentsProvider[F[_]] {
  def apply(auditRecords: List[AuditRecord]): F[List[Payment]]
}

object UnappliedPaymentsProvider {
  def apply[F[_] : Monad](paymentService: PaymentService[F]): UnappliedPaymentsProvider[F] = (auditRecords: List[AuditRecord]) => {
    val paymentQueryKeys = calculateBalanceDeltas(auditRecords)

    paymentQueryKeys.traverse {
      paymentService.query
    }.map(_.flatMap(_.QueryResponse.Payment))
  }

  // find the changes in the balance of the audit records
  private def calculateBalanceDeltas(auditRecords: List[AuditRecord]): List[PaymentQueryKey] = {
    @tailrec
    def loop(records: List[AccountsReceivableBalance], payments: List[PaymentQueryKey]): List[PaymentQueryKey] = {
      records match {
        case first :: second :: tail =>
          // a potential payment
          val updatedPayments =
            if (second.amount < first.amount)
              payments :+ PaymentQueryKey(UnappliedAmount(first.amount - second.amount),
                second.date.withZoneSameInstant(ZoneId.of("America/New_York")).toLocalDate, CustomerRef.forId(second.customerId.value))
            else
              payments

          loop(tail, updatedPayments)
        case _ => payments
      }
    }

    val withAccountsReceivablePaidStateLinesOnly =
      auditRecords
        .filterNot(_.what.eventType.contains(DELETE))
        .flatMap { record =>
          val createdDt = record.when.createdDate

          val accountsReceivableLineCustomerIdAndBalance =
            record.what.entity.TRANSACTION.toList.flatMap(_.lines.filter(_.accountReceivablePaidState.nonEmpty)).map(line => (line.customerId, line.openBalance))

          accountsReceivableLineCustomerIdAndBalance.map { case (customerId, openBalance) => AccountsReceivableBalance(openBalance, customerId, createdDt)

          }
        }
    loop(withAccountsReceivablePaidStateLinesOnly, List.empty)
  }

  private case class AccountsReceivableBalance(amount: Double, customerId: CustomerId, date: ZonedDateTime)
}

