package com.jcube.quickbooks.mappers

import cats.MonadThrow
import cats.implicits.{catsSyntaxApplicativeErrorId, catsSyntaxApplicativeId, toFunctorOps}
import com.jcube.quickbooks.model.MappingError
import com.jcube.quickbooks.model.audit.Entity
import com.jcube.quickbooks.model.audit.PaymentLink.PaymentSourceColumn
import com.jcube.quickbooks.model.online.Invoice.InvoiceId
import com.jcube.quickbooks.model.online.Payment.{PaymentId, SlimPayment}
import com.jcube.quickbooks.model.online.Payment.{LinkedTxn, PaymentLine, SlimPayment, TxnType}

class AuditToPaymentLineMapper {

  // build PaymentLines to associate the payment with the invoice
  def map[F[_] : MonadThrow](entity: Entity, invoiceId: InvoiceId): F[List[SlimPayment]] =
    for {
      transaction <- entity.TRANSACTION.map(_.pure).getOrElse(MappingError(s"TRANSACTION does not exist for Audit entity $entity").raiseError)
      links = transaction.links.toList.flatMap(_.paymentLinks).filter(_.sourceColumn == PaymentSourceColumn)
    } yield
        links.map { link =>
          SlimPayment(
            PaymentId(link.transactionId), PaymentLine(
              Amount = link.amount,
              LinkedTxn = List(
                LinkedTxn(
                  invoiceId.value,
                  TxnType = TxnType.Invoice
                )
              )
            )
          )
        }
}

