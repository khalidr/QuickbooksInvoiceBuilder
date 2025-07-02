package com.jcube.quickbooks.services

import cats.Parallel
import cats.effect.kernel.Async
import cats.implicits.{catsSyntaxApplicativeError, catsSyntaxApplicativeErrorId, catsSyntaxApplicativeId, catsSyntaxFlatMapOps, catsSyntaxMonadError, catsSyntaxOptionId, toFlatMapOps, toFunctorOps, toTraverseOps}
import cats.syntax.either._
import com.jcube.quickbooks.mappers.AuditToInvoiceMapper
import com.jcube.quickbooks.model.audit.AuditRequest.{AuditRequestOffset, DateRange}
import com.jcube.quickbooks.model.audit.Transaction.CustomerId
import com.jcube.quickbooks.model.audit.What.AuditId
import com.jcube.quickbooks.model.audit.{AuditIds, AuditRecord, AuditRecords, PageInfo}
import com.jcube.quickbooks.model.online.Invoice
import com.jcube.quickbooks.model.online.Invoice.InvoiceId
import com.jcube.quickbooks.model.{Config, IntuitResponseError}
import com.jcube.quickbooks.reporting.{InvoiceCsvLogger, ParseInvoiceCsv, RestoredItemsCsvLogger}
import com.jcube.quickbooks.syntax._
import io.circe.jawn.decode
import io.circe.syntax.EncoderOps
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger

import java.nio.file.Path
import java.time.{LocalDate, ZoneOffset, ZonedDateTime}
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

class DateRangeInterpreter[F[_] : Async : Parallel](config: Config,
                                                    itemService: ItemService[F],
                                                    accountService: AccountService[F],
                                                    invoiceService: InvoiceService[F],
                                                    auditRecordService: AuditRecordService[F],
                                                    taxCodeService: TaxCodeService[F],
                                                    taxRateService: TaxRateService[F],
                                                    csvLogger: InvoiceCsvLogger[F],
                                                    invoiceTransactionDatesRange: Option[DateRange] = None // invoice transaction dates to include
                                                   ) extends InvoiceETL[F] {
  protected val logger: Logger[F] = Slf4jLogger.getLogger[F]

  private val invLogger = Slf4jLogger.getLoggerFromName("com.jcube.quickbooks.services.invoices.json")

  private val toInvoiceFn: AuditRecord => F[Invoice] =
    new AuditToInvoiceMapper[F](accountService, itemService, taxCodeService, taxRateService, RestoredItemsCsvLogger.create[F]()).map(_)

  //todo we need to only take the first for each "what.id"
  override protected def extract(offset: AuditRequestOffset): F[(PageInfo, List[AuditRecords])] =
    auditRecordService.getDeletedRecordIds(offset)
      .flatMap(auditRecordService.getAuditRecords(_, ZonedDateTime.now()))
      .map { case (pageInfo, auditRecordsList) =>
        // only include Audit Records for invoices with transaction within the "Dates" range
        pageInfo -> auditRecordsList.filter { records =>
          records.logs.headOption.flatMap(_.what.entity.TRANSACTION.flatMap(_.date)).exists { txnDate =>
            invoiceTransactionDatesRange.forall(_.dateIsIn(txnDate.atStartOfDay(ZoneOffset.UTC)))
          }
        }
      }

  protected def transform(auditRecordsList: List[AuditRecords]): F[List[(Invoice, AuditId)]] = {
    def transform(auditRecords: AuditRecords): F[List[(Invoice, AuditId)]] = {
      auditRecords.logs.headOption.toList.traverse { auditRecord =>
        toInvoiceFn(auditRecord)
          .map(_ -> auditRecord.what.id)
          .redeemWith(
            { err =>
              logger
                .warn(err)(s"Transformation failed for AuditRecord ${auditRecord.what.id.value}, doc_num ${auditRecord.what.entity.DOC_NUM}") >>
                csvLogger.logFailure(auditRecord, err) >> List.empty[(Invoice, AuditId)].pure
            }, List.apply(_).pure)
      }.map(_.flatten)
    }

    // use semaphore here to control the number of parallel threads being used to make intuit REST calls.
    if (auditRecordsList.isEmpty)
      List.empty[(Invoice, AuditId)].pure
    else
      auditRecordsList.safeParTraverse(3) {
        transform
      }.map(_.flatten)
  }

  override protected def load(invoices: List[(Invoice, AuditId)]): F[Unit] = {
    // use a semaphore with 8 permits to ensure we dont exceed the 10 requests per second limit
    invoices
      .safeParTraverse(7) {
        //loadInvoice
        mockLoad
      }.void
  }

  private def mockLoad(invoiceAndAuditId: (Invoice, AuditId)): F[Unit] = {
    csvLogger
      .log(CustomerId
        .fromCustomerRef(invoiceAndAuditId._1.CustomerRef), invoiceAndAuditId._2, invoiceAndAuditId._1.DocNumber, invoiceAndAuditId._1.Id.getOrElse(InvoiceId("invoiceId"))) >>
      //logger.debug("Loading invoice: \n" + invoiceAndAuditId._1.asJson.noSpaces) >>
      invLogger.debug(invoiceAndAuditId._1.asJson.noSpaces) >>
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
      run(offset).flatMap {
        case p@PageInfo(totalLogs, startIndex, size) =>
          // Calculate the next offset based on the current batch size
          val nextIndex = startIndex + size
          // Continue looping if there are more records to fetch
          if (nextIndex < totalLogs) loop(AuditRequestOffset(nextIndex), p.some)
          else
            logger.debug(s"Done fetching. Total logs nextIndex $nextIndex exceeds total logs $totalLogs") >> Option.empty[PageInfo].pure
      }
    }

    loop(AuditRequestOffset.Zero, None).void
  }

  protected def run(offset: AuditRequestOffset): F[PageInfo] = for {
    pageInfoWithAuditRecords <- extract(offset)
    _ <- logger.debug(s"${pageInfoWithAuditRecords._1} Extracted AuditRecords count: ${pageInfoWithAuditRecords._2.size}")
    (pageInfo, auditRecords) = pageInfoWithAuditRecords
    invoices <- transform(auditRecords)
    _ <- logger.debug(s"Transformed ${invoices.size} invoices")
    _ <- load(invoices)
  } yield pageInfo
}

private class AuditIdListInterpreter[F[_] : Async : Parallel](
                                                               ids: List[AuditId],
                                                               config: Config,
                                                               itemService: ItemService[F],
                                                               accountService: AccountService[F],
                                                               invoiceService: InvoiceService[F],
                                                               taxCodeService: TaxCodeService[F],
                                                               taxRateService: TaxRateService[F],
                                                               auditRecordService: AuditRecordService[F],
                                                               csvLogger: InvoiceCsvLogger[F]
                                                             )
  extends DateRangeInterpreter[F](config, itemService, accountService, invoiceService, auditRecordService, taxCodeService, taxRateService, csvLogger) {

  override protected def extract(offset: AuditRequestOffset): F[(PageInfo, List[AuditRecords])] =
    AuditIds(None, ids).pure
      .flatMap(auditRecordService.getAuditRecords(_, config.dateRange.upperBound))

  override def run(): F[Unit] = super.run(AuditRequestOffset.Zero).void
}

private class AuditRecordsFileInterpreter[F[_] : Async : Parallel](path: Path,
                                                                   config: Config,
                                                                   itemService: ItemService[F],
                                                                   accountService: AccountService[F],
                                                                   invoiceService: InvoiceService[F],
                                                                   auditRecordService: AuditRecordService[F],
                                                                   taxCodeService: TaxCodeService[F],
                                                                   taxRateService: TaxRateService[F],
                                                                   csvLogger: InvoiceCsvLogger[F])
  extends DateRangeInterpreter[F](config, itemService, accountService, invoiceService, auditRecordService, taxCodeService, taxRateService, csvLogger) {

  override protected def extract(offset: AuditRequestOffset): F[(PageInfo, List[AuditRecords])] = {
    val value = decode[AuditRecords](Using.resource(Source.fromFile(path.toString)) {
      _.getLines().mkString
    })
    value.liftTo[F]
      .map(AuditRecords.toAuditIds)
      .flatMap(auditRecordService.getAuditRecords(_, config.dateRange.upperBound))
  }

  override def run(): F[Unit] = super.run(AuditRequestOffset.Zero).void
}

private class InvoiceCsvFileInterpreter[F[_] : Async : Parallel](path: Path,
                                                                 config: Config,
                                                                 itemService: ItemService[F],
                                                                 accountService: AccountService[F],
                                                                 invoiceService: InvoiceService[F],
                                                                 auditRecordService: AuditRecordService[F],
                                                                 taxCodeService: TaxCodeService[F],
                                                                 taxRateService: TaxRateService[F],
                                                                 csvLogger: InvoiceCsvLogger[F],
                                                                 invoiceTransactionDateRange: Option[DateRange])
  extends DateRangeInterpreter[F](config, itemService, accountService, invoiceService, auditRecordService, taxCodeService, taxRateService, csvLogger, invoiceTransactionDateRange) {
  override protected def extract(offset: AuditRequestOffset): F[(PageInfo, List[AuditRecords])] = {
    for {
      lines <- ParseInvoiceCsv(path)
      failedAuditIds = lines.filter(_.retry).map(_.auditId)
      deletedRecords <- auditRecordService.getAuditRecords(AuditIds.forIds(failedAuditIds), config.dateRange.upperBound)
    } yield deletedRecords
  }
}

private class AuditLogBackupInterpreter[F]

object InvoiceETL {

  case class InvoiceDateRange(min: LocalDate, max: LocalDate)

  // for a date range of when the invoice was deleted
  def forDateRange[F[_] : Async : Parallel](config: Config,
                                            itemService: ItemService[F],
                                            accountService: AccountService[F],
                                            invoiceService: InvoiceService[F],
                                            auditRecordService: AuditRecordService[F],
                                            taxCodeService: TaxCodeService[F],
                                            taxRateService: TaxRateService[F],
                                            csvLogger: InvoiceCsvLogger[F],
                                            invoiceTxnDateRange: Option[DateRange]): InvoiceETL[F] =
    new DateRangeInterpreter[F](config, itemService, accountService, invoiceService, auditRecordService, taxCodeService, taxRateService, csvLogger, invoiceTxnDateRange)

  def forAuditIds[F[_] : Async : Parallel](ids: List[AuditId],
                                           config: Config,
                                           itemService: ItemService[F],
                                           accountService: AccountService[F],
                                           invoiceService: InvoiceService[F],
                                           auditRecordService: AuditRecordService[F],
                                           taxCodeService: TaxCodeService[F],
                                           taxRateService: TaxRateService[F],
                                           csvLogger: InvoiceCsvLogger[F]
                                          ): InvoiceETL[F] =
    new AuditIdListInterpreter[F](ids, config, itemService, accountService, invoiceService, taxCodeService, taxRateService, auditRecordService, csvLogger)

  def forDeletedInvoicesFromFile[F[_] : Async : Parallel](path: Path,
                                                          config: Config,
                                                          itemService: ItemService[F],
                                                          accountService: AccountService[F],
                                                          invoiceService: InvoiceService[F],
                                                          auditRecordService: AuditRecordService[F],
                                                          taxCodeService: TaxCodeService[F],
                                                          taxRateService: TaxRateService[F],
                                                          csvLogger: InvoiceCsvLogger[F]
                                                         ): InvoiceETL[F] =
    new AuditRecordsFileInterpreter[F](path, config, itemService, accountService, invoiceService, auditRecordService, taxCodeService, taxRateService, csvLogger)

  def forInvoiceCsvFile[F[_] : Async : Parallel](path: Path,
                                                 config: Config,
                                                 itemService: ItemService[F],
                                                 accountService: AccountService[F],
                                                 invoiceService: InvoiceService[F],
                                                 taxCodeService: TaxCodeService[F],
                                                 taxRateService: TaxRateService[F],
                                                 auditRecordService: AuditRecordService[F],
                                                 csvLogger: InvoiceCsvLogger[F],
                                                 invoiceTransactionDateRange: Option[DateRange]
                                                ): InvoiceETL[F] =
    new InvoiceCsvFileInterpreter[F](path, config, itemService, accountService, invoiceService, auditRecordService, taxCodeService, taxRateService, csvLogger, invoiceTransactionDateRange)

  def forAuditBackup[F[_]: Async : Parallel](itemService: ItemService[F],
                                             accountService: AccountService[F],
                                             invoiceService: InvoiceService[F],
                                             auditRecordService: AuditRecordService[F],
                                             taxCodeService: TaxCodeService[F],
                                             taxRateService: TaxRateService[F],
                                             csvLogger: InvoiceCsvLogger[F] ): InvoiceETL[F] = ???
}
