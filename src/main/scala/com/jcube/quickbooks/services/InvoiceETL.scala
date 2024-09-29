package com.jcube.quickbooks.services

import cats.Parallel
import cats.effect.kernel.Async
import cats.effect.std.Semaphore
import cats.implicits.{
  catsSyntaxApplicativeError, catsSyntaxApplicativeErrorId, catsSyntaxApplicativeId,
  catsSyntaxFlatMapOps, catsSyntaxMonadError, catsSyntaxOptionId, catsSyntaxParallelTraverse1, toFlatMapOps, toFunctorOps, toTraverseOps
}
import cats.syntax.either._
import com.jcube.quickbooks.mappers.AuditToInvoiceMapper
import com.jcube.quickbooks.model.audit.AuditRequest.AuditRequestOffset
import com.jcube.quickbooks.model.audit.Transaction.CustomerId
import com.jcube.quickbooks.model.audit.What.AuditId
import com.jcube.quickbooks.model.audit.{AuditIds, AuditRecord, AuditRecords, PageInfo}
import com.jcube.quickbooks.model.online.Invoice
import com.jcube.quickbooks.model.online.Invoice.InvoiceId
import com.jcube.quickbooks.model.{Config, IntuitResponseError}
import com.jcube.quickbooks.reporting.{InvoiceCsvLogger, ParseInvoiceCsv, RestoredItemsCsvLogger}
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

  protected def transform(auditRecords: List[AuditRecords]): F[List[(Invoice, AuditId)]]

  protected def load(invoices: List[(Invoice, AuditId)]): F[Unit]

  def run(): F[Unit]
}

private class DateRangeInterpreter[F[_] : Async : Parallel](config: Config,
                                                            itemService: ItemService[F],
                                                            accountService: AccountService[F],
                                                            invoiceService: InvoiceService[F],
                                                            auditRecordService: AuditRecordService[F],
                                                            csvLogger: InvoiceCsvLogger[F]
                                                           ) extends InvoiceETL[F] {
  private val logger: Logger[F] = Slf4jLogger.getLogger[F]

  //todo should be best effort, so recover from failures
  protected val toInvoiceFn: AuditRecord => F[Invoice] = new AuditToInvoiceMapper[F](accountService, itemService, RestoredItemsCsvLogger.create[F]()).map(_)

  //todo we need to only take the first for each "what.id"
  override protected def extract(offset: AuditRequestOffset): F[(PageInfo, List[AuditRecords])] =
    auditRecordService.getDeletedRecordIds(offset)
      .flatMap(auditRecordService.getDeletedRecords(_, ZonedDateTime.now()))

  protected def transform(auditRecordsList: List[AuditRecords]): F[List[(Invoice, AuditId)]] = {
    def transform(auditRecords: AuditRecords): F[List[(Invoice, AuditId)]] = {
      auditRecords.logs.headOption.toList.traverse { auditRecord =>
        toInvoiceFn(auditRecord)
          .map(_ -> auditRecord.what.id)
          .redeemWith(
            {
              case response: IntuitResponseError if response.status.isServerError || response.status.isClientError =>
                response.raiseError[F, List[(Invoice, AuditId)]]

              case err =>
                logger
                  .warn(err)(s"Transformation failed for AuditRecord ${auditRecord.what.id.value}, doc_num ${auditRecord.what.entity.DOC_NUM}") >>
                  csvLogger.logFailure(auditRecord, err) >> List.empty[(Invoice, AuditId)].pure
            }, List.apply(_).pure)
      }.map(_.flatten)
    }

    // use semaphore here to control the number of parallel threads being used to make intuit REST calls.
    Semaphore(3).flatMap { sem =>
      auditRecordsList.parTraverse { records =>
        for {
          _ <- sem.acquire
          transformed <- transform(records)
          _ <- sem.release
        } yield transformed
      }.map(_.flatten)
    }
  }

  override protected def load(invoices: List[(Invoice, AuditId)]): F[Unit] = {
    // use a semaphore with 8 permits to ensure we dont exceed the 10 requests per second limit
    Semaphore(8).flatMap { sem =>
      invoices.parTraverse { invoiceAndAuditId =>
        //mockLoad
        for {
          _ <- sem.acquire
          _ <- loadInvoice(invoiceAndAuditId)
          _ <- sem.release
        }
        yield ()
      }.void
    }
  }


  private def mockLoad(invoiceAndAuditId: (Invoice, AuditId)): F[Unit] = {
    csvLogger
      .log(CustomerId
        .fromCustomerRef(invoiceAndAuditId._1.CustomerRef), invoiceAndAuditId._2, invoiceAndAuditId._1.DocNumber, invoiceAndAuditId._1.Id.getOrElse(InvoiceId("invoiceId"))) >>
      logger.debug("Loading invoice: \n" + invoiceAndAuditId._1.asJson.noSpaces) >>
      ().pure
  }

  private def loadInvoice(invoiceAndAuditId: (Invoice, AuditId)): F[Unit] = {
    val (invoice, auditId) = invoiceAndAuditId
    val resultF = for {
      invoiceId <- invoiceService.create(invoice)
      _ <- csvLogger.log(CustomerId(invoice.CustomerRef.value), auditId, invoice.DocNumber, invoiceId)
    } yield ()

    resultF.recoverWith {
      case err =>
        logger.warn(err)(s"Load failed for AuditRecord with audit id ${auditId.value}") >>
          csvLogger.logFailure(auditId, CustomerId.fromCustomerRef(invoice.CustomerRef).some, invoice.DocNumber.value.some, err.getMessage) >>
          ().pure
    }
  }

  override def run(): F[Unit] = {

    def loop(offset: AuditRequestOffset, pageInfo: Option[PageInfo]): F[Option[PageInfo]] = {
      //loop if its the first time or there is still more to fetch
      logger.info("PageInfo: " + pageInfo.toString) >> {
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
    _ <- logger.debug(s"${pageInfoWithAuditRecords._1} Extracted AuditRecords count: ${pageInfoWithAuditRecords._2.size}")
    (pageInfo, auditRecords) = pageInfoWithAuditRecords
    invoices <- transform(auditRecords)
    _ <- load(invoices)
  } yield pageInfo
}

private class AuditIdListInterpreter[F[_] : Async : Parallel](
                                                               ids: List[AuditId],
                                                               config: Config,
                                                               itemService: ItemService[F],
                                                               accountService: AccountService[F],
                                                               invoiceService: InvoiceService[F],
                                                               auditRecordService: AuditRecordService[F],
                                                               csvLogger: InvoiceCsvLogger[F]
                                                             )
  extends DateRangeInterpreter[F](config, itemService, accountService, invoiceService, auditRecordService, csvLogger) {

  override protected def extract(offset: AuditRequestOffset): F[(PageInfo, List[AuditRecords])] =
    AuditIds(None, ids).pure
      .flatMap(auditRecordService.getDeletedRecords(_, config.dateRange.upperBound))

  override def run(): F[Unit] = super.run(AuditRequestOffset.Zero).void
}

private class AuditRecordsFileInterpreter[F[_] : Async : Parallel](path: Path,
                                                                   config: Config,
                                                                   itemService: ItemService[F],
                                                                   accountService: AccountService[F],
                                                                   invoiceService: InvoiceService[F],
                                                                   auditRecordService: AuditRecordService[F],
                                                                   csvLogger: InvoiceCsvLogger[F])
  extends DateRangeInterpreter[F](config, itemService, accountService, invoiceService, auditRecordService, csvLogger) {

  override protected def extract(offset: AuditRequestOffset): F[(PageInfo, List[AuditRecords])] = {
    val value = decode[AuditRecords](Using.resource(Source.fromFile(path.toString)) {
      _.getLines().mkString
    })
    value.liftTo[F]
      .map(AuditRecords.toAuditIds)
      .flatMap(auditRecordService.getDeletedRecords(_, config.dateRange.upperBound))
  }

  override def run(): F[Unit] = super.run(AuditRequestOffset.Zero).void
}

private class InvoiceCsvFileInterpreter[F[_] : Async : Parallel](path: Path,
                                                                 config: Config,
                                                                 itemService: ItemService[F],
                                                                 accountService: AccountService[F],
                                                                 invoiceService: InvoiceService[F],
                                                                 auditRecordService: AuditRecordService[F],
                                                                 csvLogger: InvoiceCsvLogger[F])
  extends DateRangeInterpreter[F](config, itemService, accountService, invoiceService, auditRecordService, csvLogger) {
  override protected def extract(offset: AuditRequestOffset): F[(PageInfo, List[AuditRecords])] = {
    for {
      lines <- ParseInvoiceCsv(path)
      failedAuditIds = lines.filter(_.retry).map(_.auditId)
      deletedRecords <- auditRecordService.getDeletedRecords(AuditIds.forIds(failedAuditIds), config.dateRange.upperBound)
    } yield deletedRecords
  }
}

object InvoiceETL {
  def forDateRange[F[_] : Async : Parallel](config: Config,
                                            itemService: ItemService[F],
                                            accountService: AccountService[F],
                                            invoiceService: InvoiceService[F],
                                            auditRecordService: AuditRecordService[F],
                                            csvLogger: InvoiceCsvLogger[F]): InvoiceETL[F] =
    new DateRangeInterpreter[F](config, itemService, accountService, invoiceService, auditRecordService, csvLogger)

  def forAuditIds[F[_] : Async : Parallel](ids: List[AuditId],
                                           config: Config,
                                           itemService: ItemService[F],
                                           accountService: AccountService[F],
                                           invoiceService: InvoiceService[F],
                                           auditRecordService: AuditRecordService[F],
                                           csvLogger: InvoiceCsvLogger[F]
                                          ): InvoiceETL[F] =
    new AuditIdListInterpreter[F](ids, config, itemService, accountService, invoiceService, auditRecordService, csvLogger)

  def forDeletedInvoicesFromFile[F[_] : Async : Parallel](path: Path,
                                                          config: Config,
                                                          itemService: ItemService[F],
                                                          accountService: AccountService[F],
                                                          invoiceService: InvoiceService[F],
                                                          auditRecordService: AuditRecordService[F],
                                                          csvLogger: InvoiceCsvLogger[F]
                                                         ): InvoiceETL[F] =
    new AuditRecordsFileInterpreter[F](path, config, itemService, accountService, invoiceService, auditRecordService, csvLogger)

  def forInvoiceCsvFile[F[_] : Async : Parallel](path: Path,
                                                 config: Config,
                                                 itemService: ItemService[F],
                                                 accountService: AccountService[F],
                                                 invoiceService: InvoiceService[F],
                                                 auditRecordService: AuditRecordService[F],
                                                 csvLogger: InvoiceCsvLogger[F]
                                                ): InvoiceETL[F] =
    new InvoiceCsvFileInterpreter[F](path, config, itemService, accountService, invoiceService, auditRecordService, csvLogger)
}
