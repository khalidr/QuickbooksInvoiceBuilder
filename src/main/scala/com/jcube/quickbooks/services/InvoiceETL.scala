package com.jcube.quickbooks.services

import cats.effect.kernel.Async
import cats.implicits.{catsSyntaxApplicativeErrorId, catsSyntaxApplicativeId, catsSyntaxFlatMapOps, catsSyntaxMonadError, catsSyntaxOptionId, toFlatMapOps, toFunctorOps, toTraverseOps}
import cats.syntax.either._
import com.jcube.quickbooks.mappers.AuditToInvoiceMapper
import com.jcube.quickbooks.model.audit.AuditRequest.AuditRequestOffset
import com.jcube.quickbooks.model.audit.What.AuditId
import com.jcube.quickbooks.model.audit.{AuditIds, AuditRecord, AuditRecords, PageInfo}
import com.jcube.quickbooks.model.online.Invoice.InvoiceId
import com.jcube.quickbooks.model.online.InvoiceWithPayments.linkPaymentsToInvoice
import com.jcube.quickbooks.model.online.{Invoice, InvoiceWithPayments}
import com.jcube.quickbooks.model.{Config, IntuitResponseError}
import io.circe.jawn.decode
import io.circe.syntax.EncoderOps
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger

import java.nio.file.Path
import java.time.ZonedDateTime
import scala.io.Source
import scala.language.postfixOps
import scala.util.Using

/*
Production servers
500 requests per minute, per realm ID.
10 concurrent requests per realm ID and app.
Recommended maximum number of payloads in a single batch request is 30.
Throttled at 40 requests per minute, per realm ID.

https://developer.intuit.com/app/developer/qbo/docs/learn/rest-api-features
 */
trait InvoiceETL[F[_]] {

  protected def extract(offset: AuditRequestOffset): F[(PageInfo, List[AuditRecords])]

  protected def transform(auditRecords: List[AuditRecords]): F[List[InvoiceWithPayments[F]]]

  protected def load(invoices: List[InvoiceWithPayments[F]]): F[Unit]

  def run(): F[Unit]
}

private class DateRangeInterpreter[F[_] : Async](config: Config,
                                                 itemService: ItemService[F],
                                                 accountService: AccountService[F],
                                                 invoiceService: InvoiceService[F],
                                                 paymentService: PaymentService[F],
                                                 auditRecordService: AuditRecordService[F],
                                                 unappliedPaymentsProvider: UnappliedPaymentsProvider[F]) extends InvoiceETL[F] {
  implicit val logger: Logger[F] = Slf4jLogger.getLogger[F]

  //todo should be best effort, so recover from failures
  private val toInvoiceFn: AuditRecord => F[Invoice] = new AuditToInvoiceMapper[F](accountService, itemService).map(_)

  //todo we need to only take the first for each "what.id"
  override protected def extract(offset: AuditRequestOffset): F[(PageInfo, List[AuditRecords])] =
    auditRecordService.getDeletedIds(config.dateRange, offset)
      .flatMap(auditRecordService.getDeletedInvoices(_, ZonedDateTime.now()))

  protected def transform(auditRecords: List[AuditRecords]): F[List[InvoiceWithPayments[F]]] = {
    def transform(auditRecords: AuditRecords): F[List[InvoiceWithPayments[F]]] = {
      auditRecords.logs.traverse { auditRecord =>
        toInvoiceFn(auditRecord)
          .redeemWith(
            {
              case response: IntuitResponseError if response.status.isServerError || response.status.isClientError =>
                response.raiseError[F, List[InvoiceWithPayments[F]]]

              case err =>
                logger
                  .warn(err)(s"Transformation failed for AuditRecord ${auditRecord.what.id.value}, doc_num ${auditRecord.what.entity.DOC_NUM}") >>
                  List.empty[InvoiceWithPayments[F]].pure
            },
            { invoice =>
              unappliedPaymentsProvider(auditRecords.logs)
                .map { payments =>
                  List(InvoiceWithPayments(invoice, linkPaymentsToInvoice(_, payments)))
                }
            })
      }.map(_.flatten)
    }

    auditRecords.map(transform).sequence.map(_.flatten)
  }

  override protected def load(invoices: List[InvoiceWithPayments[F]]): F[Unit] =
    invoices.traverse { invoiceWithPayments =>
      loadInvoiceAndLinkPayments(invoiceWithPayments)
    }.void

  private def loadInvoiceAndLinkPayments(invoiceWithPayments: InvoiceWithPayments[F]): F[Unit] = {
    import invoiceWithPayments._
//    val resultF = for {
//      invoiceId <- invoiceService.create(invoice)
//      linkedPayments <- paymentsToLinkFn(invoiceId)
//      _ <- paymentService.update(linkedPayments)
//    } yield ()
//
//    resultF.recoverWith {
//      case err =>
//        logger.warn(err)(s"Load failed for AuditRecord with doc_num ${invoice.DocNumber}") >>
//          ().pure
//    }

        val pmts = paymentsToLinkFn(InvoiceId("sample"))
        import io.circe.generic.auto._

        val x= for {
        pmt <- pmts.map(_.map(_.asJson.spaces2))
        _ <- pmt.map(p => logger.debug(s"setting payment json $p")).map(_.void).sequence
        _ <- logger.info("loading invoice: " + invoice.asJson.spaces2)
        } yield ()

    x
  }

  override def run(): F[Unit] = {

    def loop(offset: AuditRequestOffset, pageInfo: Option[PageInfo]): F[Option[PageInfo]] = {
      //loop if its the first time or there is still more to fetch
      logger.error("PageInfo: " + pageInfo.toString) >> {
        pageInfo match {
          case None =>
            run(offset).flatMap {
              case p@PageInfo(totalLogs, startIndex, _) =>
                if (startIndex < totalLogs)
                  loop(AuditRequestOffset(startIndex), p.some)
                else Option.empty[PageInfo].pure
            }

          case Some(_) =>
            run(offset).flatMap {
              case p@PageInfo(totalLogs, startIndex, _) =>
                if (startIndex < totalLogs)
                  loop(AuditRequestOffset(startIndex + config.batchSize.value), p.some)
                else Option.empty[PageInfo].pure
            }
        }
      }
    }

    loop(AuditRequestOffset.Zero, None).void
  }

  protected def run(offset: AuditRequestOffset): F[PageInfo] = for {
    pageInfoWithAuditRecords <- extract(offset)
    (pageInfo, auditRecords) = pageInfoWithAuditRecords
    invoices <- transform(auditRecords)
    _ <- load(invoices)
  } yield pageInfo
}

private class AuditIdListInterpreter[F[_] : Async](
                                                    ids: List[AuditId],
                                                    config: Config,
                                                    itemService: ItemService[F],
                                                    accountService: AccountService[F],
                                                    invoiceService: InvoiceService[F],
                                                    paymentService: PaymentService[F],
                                                    auditRecordService: AuditRecordService[F],
                                                    paymentProvider: UnappliedPaymentsProvider[F])
  extends DateRangeInterpreter[F](config, itemService, accountService, invoiceService, paymentService, auditRecordService, paymentProvider) {

  override protected def extract(offset: AuditRequestOffset): F[(PageInfo, List[AuditRecords])] =
    AuditIds(None, ids).pure
      .flatMap(auditRecordService.getDeletedInvoices(_, config.dateRange.upperBound))

  override def run(): F[Unit] = super.run(AuditRequestOffset.Zero).void
}

private class AuditRecordsFileInterpreter[F[_] : Async](path: Path,
                                                        config: Config,
                                                        itemService: ItemService[F],
                                                        accountService: AccountService[F],
                                                        invoiceService: InvoiceService[F],
                                                        paymentService: PaymentService[F],
                                                        auditRecordService: AuditRecordService[F],
                                                        paymentProvider: UnappliedPaymentsProvider[F])
  extends DateRangeInterpreter[F](config, itemService, accountService, invoiceService, paymentService, auditRecordService, paymentProvider) {

  override protected def extract(offset: AuditRequestOffset): F[(PageInfo, List[AuditRecords])] = {
    val value = decode[AuditRecords](Using.resource(Source.fromFile(path.toString)) {
      _.getLines().mkString
    })
    value.liftTo[F]
      .map(AuditRecords.toAuditIds)
      .flatMap(auditRecordService.getDeletedInvoices(_, ZonedDateTime.now()))
  }

  override def run(): F[Unit] = super.run(AuditRequestOffset.Zero).void
}

object InvoiceETL {
  def forDateRange[F[_] : Async](config: Config,
                                 itemService: ItemService[F],
                                 accountService: AccountService[F],
                                 invoiceService: InvoiceService[F],
                                 paymentService: PaymentService[F],
                                 auditRecordService: AuditRecordService[F],
                                 paymentProvider: UnappliedPaymentsProvider[F]): InvoiceETL[F] =
    new DateRangeInterpreter[F](config, itemService, accountService, invoiceService, paymentService, auditRecordService, paymentProvider)

  def forAuditIds[F[_] : Async](ids: List[AuditId],
                                config: Config,
                                itemService: ItemService[F],
                                accountService: AccountService[F],
                                invoiceService: InvoiceService[F],
                                paymentService: PaymentService[F],
                                auditRecordService: AuditRecordService[F],
                                paymentProvider: UnappliedPaymentsProvider[F]): InvoiceETL[F] =
    new AuditIdListInterpreter[F](ids, config, itemService, accountService, invoiceService, paymentService, auditRecordService, paymentProvider)

  def forDeletedInvoicesFromFile[F[_] : Async](path: Path,
                                               config: Config,
                                               itemService: ItemService[F],
                                               accountService: AccountService[F],
                                               invoiceService: InvoiceService[F],
                                               paymentService: PaymentService[F],
                                               auditRecordService: AuditRecordService[F],
                                               paymentProvider: UnappliedPaymentsProvider[F]): InvoiceETL[F] =
    new AuditRecordsFileInterpreter[F](path, config, itemService, accountService, invoiceService, paymentService, auditRecordService, paymentProvider)
}
