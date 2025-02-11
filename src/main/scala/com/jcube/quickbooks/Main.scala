package com.jcube.quickbooks

import cats.effect.std.Semaphore
import cats.effect.{IO, IOApp}
import cats.implicits.{catsSyntaxApplicativeErrorId, catsSyntaxApplicativeId, catsSyntaxOptionId, catsSyntaxParallelTraverse1}
import cats.syntax.either._
import com.jcube.quickbooks.model.audit.Transaction.CustomerId
import com.jcube.quickbooks.model.audit.What.AuditId
import com.jcube.quickbooks.model.online.{Invoice, InvoiceIdWithAuditId}
import com.jcube.quickbooks.model.{Config, GeneralError}
import com.jcube.quickbooks.reporting.ParseInvoiceCsv.InvoiceReportLine
import com.jcube.quickbooks.reporting.{InvoiceCsvLogger, NoopInvoiceLogger, ParseInvoiceCsv}
import com.jcube.quickbooks.services.{AccountService, AuditRecordService, InvoiceETL, InvoiceService, ItemService, PaymentLinker, PaymentService, TaxCodeService, TaxRateService, UnappliedPaymentsProvider}
import io.circe.generic.auto._
import io.circe.parser
import io.circe.syntax.EncoderOps
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger

import java.nio.file.Paths
import scala.io.Source
import scala.sys.exit
import scala.util.Using

object Main extends IOApp.Simple {

  private val includeInvoiceDates = None //DateRange(LocalDate.of(2014,Month.JANUARY, 1).atStartOfDay(ZoneOffset.UTC),  LocalDate.of(2014, Month.DECEMBER, 31).atStartOfDay(ZoneOffset.UTC)).some // 0
  //private val includeInvoiceDates = DateRange(LocalDate.of(2016, Month.JANUARY, 1).atStartOfDay(ZoneOffset.UTC), LocalDate.of(2017, Month.DECEMBER, 31).atStartOfDay(ZoneOffset.UTC)).some

  override def run: IO[Unit] =
    for {
      config <- Config.load().liftTo[IO]
      accountSvc = AccountService[IO](config)
      itemSvc = ItemService[IO](config)
      invoiceSvc = InvoiceService[IO](config)
      csvLogger = InvoiceCsvLogger.create[IO]()
      taxCodeService = TaxCodeService[IO](config)
      taxRateService = TaxRateService[IO](config)
      auditService = AuditRecordService[IO](config, csvLogger)
      _ <- InvoiceETL.forDateRange(config, itemSvc, accountSvc, invoiceSvc, auditService, taxCodeService, taxRateService, csvLogger, includeInvoiceDates).run()
    } yield ()

}

object FromFileMain extends IOApp.Simple {

  println("Enter file path for deleted audit records:")
  private val pathStr = scala.io.StdIn.readLine()
  private val path = Paths.get(pathStr)

  if (!path.toFile.exists()) {
    println(s"file $path does not exist")
    exit()
  }

  override def run: IO[Unit] =
    for {
      config <- Config.load().liftTo[IO]
      accountSvc = AccountService[IO](config)
      itemSvc = ItemService[IO](config)
      invoiceSvc = InvoiceService[IO](config)
      csvLogger = InvoiceCsvLogger.create[IO]()
      auditService = AuditRecordService[IO](config, csvLogger)
      taxCodeService = TaxCodeService[IO](config)
      taxRateService = TaxRateService[IO](config)
      _ <- InvoiceETL.forDeletedInvoicesFromFile(
        path,
        config,
        itemSvc,
        accountSvc,
        invoiceSvc,
        auditService,
        taxCodeService,
        taxRateService,
        csvLogger
      ).run()
    } yield ()
}

object FromInvoiceCsv extends IOApp.Simple {

  println("Enter invoice csv file path:")
  private val pathStr = scala.io.StdIn.readLine()
  private val path = Paths.get(pathStr)

  if (!path.toFile.exists()) {
    println(s"file $path does not exist")
    exit()
  }

  override def run: IO[Unit] =
    for {
      config <- Config.load().liftTo[IO]
      accountSvc = AccountService[IO](config)
      itemSvc = ItemService[IO](config)
      invoiceSvc = InvoiceService[IO](config)
      csvLogger = InvoiceCsvLogger.create[IO]()
      auditService = AuditRecordService[IO](config, csvLogger)
      taxCodeService = TaxCodeService[IO](config)
      taxRateService = TaxRateService[IO](config)
      _ <- InvoiceETL.forInvoiceCsvFile(path, config, itemSvc, accountSvc, invoiceSvc, taxCodeService, taxRateService, auditService, csvLogger, None).run()
    } yield ()
}

object LinkPaymentsMain extends IOApp.Simple {
  println("Enter invoice csv file path:")
  private val pathStr = scala.io.StdIn.readLine()
  private val path = Paths.get(pathStr)

  if (!path.toFile.exists()) {
    println(s"file $path does not exist")
    exit()
  }

  println("Run in DryRun mode? (y/n)")

  private val dryRun = scala.io.StdIn.readLine().toLowerCase == "y"

  implicit val logger: Logger[IO] = Slf4jLogger.getLogger[IO]

  override def run: IO[Unit] =
    for {
      _ <- if (dryRun) logger.info("----- RUNNING IN DRY RUN MODE. NOT LINKING PAYMENTS. -----") else IO.unit
      config <- Config.load().liftTo[IO]
      reportLines <- ParseInvoiceCsv[IO](path)
      invoiceSvc = InvoiceService[IO](config)
      reportingLinesWithInvoices = reportLines.filter(_.success)
      invoiceIdWithAuditId <-
        Semaphore[IO](4).flatMap { sem =>
          def fn(line: InvoiceReportLine): IO[InvoiceIdWithAuditId] =
            invoiceSvc.getByDocNumber(line.docNumber)
              .map(_.flatMap(_.Id.map(invoiceId => InvoiceIdWithAuditId(invoiceId.some, line.auditId))))
              .flatMap(
                _.map(_.pure[IO])
                  .getOrElse(GeneralError(s"Invoice Id for audit record ${line.auditId} not found.").raiseError[IO, InvoiceIdWithAuditId]))
              .recoverWith {
                case err =>
                  logger.warn(err)(s"Error getting invoice for audit record ${line.auditId}") >> IO.pure(InvoiceIdWithAuditId(None, line.auditId))
              }

          reportingLinesWithInvoices.parTraverse { line =>
            for {
              _ <- sem.acquire
              result <- fn(line)
              _ <- sem.release
            } yield result
          }
        }
      paymentService = PaymentService[IO](config)
      csvLogger = new NoopInvoiceLogger[IO]
      auditService = AuditRecordService[IO](config, csvLogger)
      paymentProvider = UnappliedPaymentsProvider(paymentService)
      paymentLinker = PaymentLinker(auditService, paymentService, paymentProvider, dryRun)
      _ <- paymentLinker.linkToInvoices(invoiceIdWithAuditId)
    } yield ()
}

object LoadInvoicesFromFile extends IOApp.Simple {
  private val years = List(2016, 2017)
  override def run: IO[Unit] =
    for {
      config <- Config.load().liftTo[IO]
      invoiceSvc = InvoiceService[IO](config)
      csvLogger = InvoiceCsvLogger.create[IO]()
      source = Source.fromFile("logs/invoices_json.txt")
      invoices = Using.resource(source) { source =>
        source.getLines().toList.zipWithIndex.flatMap { case (line, idx) =>
          if (!line.isBlank) {
            val (auditId, json) = line.splitAt(line.indexOf(","))
            parser.parse(json.drop(1))
              .flatMap {
                _.as[Invoice].map(AuditId(auditId) -> _)
              }.leftMap { e =>
                println(s"----error on line $idx")
                e
              }.some
          } else
            None
        }
      }

      list = invoices.flatMap {
        case Left(l) =>
          println(s"Error parsing invoice from file ${l} ")
          None

        case Right(r@(_, invoice)) =>
          if (invoice.TxnDate.exists(date => years.contains(date.getYear))) {
            /*def fn() = invoiceSvc.create(invoice).flatMap { id =>
                //InvoiceId("invoiceId").pure[IO].flatMap { id =>
                csvLogger
                  .log(CustomerId
                    .fromCustomerRef(invoice.CustomerRef), auditId, invoice.DocNumber, id)
              }
              .recoverWith {
                case err =>
                  csvLogger.logFailure(auditId, CustomerId.fromCustomerRef(invoice.CustomerRef).some, invoice.DocNumber.value.some, err.getMessage)
              }

            Some(fn _)*/
            Some(r)
          }
          else
            None
      }
      sem <- Semaphore[IO](7)

      _ <- list.parTraverse { case (auditId, invoice) =>
        def fn = invoiceSvc.create(invoice).flatMap { id =>
            //InvoiceId("invoiceId").pure[IO].flatMap { id =>
            csvLogger
              .log(CustomerId
                .fromCustomerRef(invoice.CustomerRef), auditId, invoice.DocNumber, id)
          }
          .recoverWith {
            case err =>
              csvLogger.logFailure(auditId, CustomerId.fromCustomerRef(invoice.CustomerRef).some, invoice.DocNumber.value.some, err.getMessage)
          }

        for {
          _ <- sem.acquire
          result <- fn
          _ <- sem.release
        } yield result

      }
    } yield ()
}
