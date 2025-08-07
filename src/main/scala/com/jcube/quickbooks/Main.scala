package com.jcube.quickbooks

import cats.effect.std.Semaphore
import cats.effect.{IO, IOApp}
import cats.implicits.{catsSyntaxApplicativeErrorId, catsSyntaxApplicativeId, catsSyntaxOptionId, catsSyntaxParallelTraverse1, toTraverseOps}
import cats.syntax.either._
import com.jcube.quickbooks.model.audit.AuditRecord
import com.jcube.quickbooks.model.audit.AuditRequest.DateRange
import com.jcube.quickbooks.model.audit.AuditRequest.EventType.DELETE
import com.jcube.quickbooks.model.audit.Transaction.CustomerId
import com.jcube.quickbooks.model.audit.What.AuditId
import com.jcube.quickbooks.model.online.{Invoice, InvoiceWithAuditId, TxnType}
import com.jcube.quickbooks.model.{AppError, Config, GeneralError}
import com.jcube.quickbooks.reporting.ParseInvoiceCsv.InvoiceReportLine
import com.jcube.quickbooks.reporting.{InvoiceCsvLogger, LoadAuditRecords, ParseInvoiceCsv, PaymentLinkerCsvLogger}
import com.jcube.quickbooks.services.{AccountService, AuditRecordService, InvoiceETL, InvoiceService, ItemService, PaymentLinker, PaymentService, TaxCodeService, TaxRateService, UnappliedPaymentsProvider}
import io.circe.generic.auto._
import io.circe.parser
import io.circe.syntax.EncoderOps
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger

import java.nio.file.{Path, Paths}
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
  println("This program will link payments to invoices based on the invoice csv file provided.")
  println("Enter invoice csv file path <press enter for the default> :")

  private val defaultPath = "logs/run_december_4/invoices.all_restored.csv"
  private val pathStr = scala.io.StdIn.readLine()
  private val path = Paths.get(if(pathStr.isBlank)defaultPath else pathStr)

  if (!path.toFile.exists()) {
    println(s"file $path does not exist")
    exit()
  }

  println("Enter customer Id to filter <press enter to process all>:")
  private val maybeCustomerId = Option(scala.io.StdIn.readLine())

  println("Enter Year to filter <press enter to prcess all>:")
  private val maybeYear = Option(scala.io.StdIn.readLine())

  println("Enter the path to the audit records json file <press enter to accept default location>:")
  private val jsonPathStr = scala.io.StdIn.readLine()
  private val auditRecordsJson:Path = if(jsonPathStr.trim.isEmpty || jsonPathStr.trim.isBlank) Paths.get("logs/auditlog_json.txt") else Paths.get(jsonPathStr)

  println("filter docNumbers in the csv file <enter file name or press enter to skip>:")
  private val filterDocNumbersFile = scala.io.StdIn.readLine().trim match {
    case "" => None
    case fileName => Some(Paths.get(fileName))
  }

  println(s"Choose algorithm to link payments to invoices:")
  println("1. Link payments using Audit Records")
  println("2. Link payments using balance of invoices")

  private val choice = scala.io.StdIn.readLine().toIntOption.getOrElse {
    println("Invalid choice. Please enter 1 or 2.")
    exit()
  }

  private val linkUsingAuditRecords = choice == 1

  println("Run in DryRun mode? (y/n)")
  private val dryRun = {
    val input = scala.io.StdIn.readLine().trim.toLowerCase
    input match {
      case "y" | "yes" => true
      case "n" | "no" => false
      case other =>
        println(s"Invalid input. $other")
        exit()
    }
  }

  implicit val logger: Logger[IO] = Slf4jLogger.getLogger[IO]

  override def run: IO[Unit] =
    for {
      _ <- if (dryRun) logger.info("----- RUNNING IN DRY RUN MODE. NOT LINKING PAYMENTS. -----") else IO.unit
      config <- Config.load().liftTo[IO]
      reportLines <- ParseInvoiceCsv[IO](path)
      invoiceSvc = InvoiceService[IO](config)
      reportLinesFilteredByCustomer = maybeCustomerId match {
        case Some(customerId) if customerId.nonEmpty => reportLines.filter(_.customer.value == customerId)
        case _ => reportLines
      }
      reportLinesFilterdByDocNumbers = filterDocNumbersFile match {
        case Some(file) if file.toFile.exists() =>
          val docNumbers = Using.resource(Source.fromFile(file.toFile)) { source =>
            source.getLines().toList.map(_.trim).filter(_.nonEmpty).map(docNumber => Invoice.DocNumber(docNumber))
          }
          reportLinesFilteredByCustomer.filter(line => docNumbers.contains(line.docNumber))
        case _ => reportLinesFilteredByCustomer
      }
      paymentLinkerCsvLogger = PaymentLinkerCsvLogger[IO]()
      reportingLinesWithInvoices = reportLinesFilterdByDocNumbers.distinctBy(_.auditId).filter(_.success)
      invoicesWithAuditIds <-
        Semaphore[IO](4).flatMap { sem =>
          def fn(line: InvoiceReportLine): IO[InvoiceWithAuditId] =
            invoiceSvc.getByDocNumber(line.docNumber) // need to fetch the invoice by DocNumber since I goofed the initial run and didn't write the newly created invoiceId to the csv
              .flatMap(_.map(invoice => InvoiceWithAuditId(invoice.some, line.auditId)).map(_.pure[IO])
                .getOrElse(GeneralError(s"Invoice with docNumber ${line.docNumber.value} and auditId ${line.auditId.value} not found.").raiseError[IO, InvoiceWithAuditId]))
              .recoverWith {
                case err => logger.warn(err)(s"Error getting invoice for audit record ${line.auditId}") >> paymentLinkerCsvLogger.logFailure(customer = line.customer, docNumber = line.docNumber, line.auditId, error = err, dryRun = dryRun) >>
                  IO.pure(InvoiceWithAuditId(None, line.auditId))
              }

          reportingLinesWithInvoices.parTraverse { line =>
            for {
              _ <- sem.acquire
              result <- fn(line)
              _ <- sem.release
            } yield result
          }
        }
      invoicesWithAuditIdsByDate =
        maybeYear match {
          case Some(year) if year.nonEmpty =>
            invoicesWithAuditIds.filter { line =>
              line.invoice.exists { inv =>
                inv.TxnDate.exists(date => date.getYear == year.toInt)
              }
            }
          case _ => invoicesWithAuditIds
        }
      paymentService = PaymentService[IO](config)
      //paymentProvider = new UnappliedPaymentMatcherInterpreter(paymentService)
      auditRecords <- loadAuditRecords(auditRecordsJson, config.dateRange).liftTo[IO]
      paymentProvider = UnappliedPaymentsProvider(paymentService, auditRecords)
      paymentLinker = PaymentLinker(paymentService, paymentProvider, dryRun, paymentLinkerCsvLogger)
      _ <- if(linkUsingAuditRecords) paymentLinker.linkPaymentsToInvoicesUsingAuditRecord(invoicesWithAuditIdsByDate) else paymentLinker.linkPaymentsToInvoicesUsingBalanceAmount(invoicesWithAuditIds)
    } yield ()

  //"logs/auditlog_json.txt"
  private def loadAuditRecords(auditRecordsPath: Path, range: DateRange): Either[AppError, Map[AuditId, List[AuditRecord]]] = {
    val auditRecordsOrError = LoadAuditRecords(auditRecordsPath)

    for {
      auditRecords <- auditRecordsOrError
      _ <- auditRecordsOrError.leftMap { e =>
        println(s"Error loading audit records from file $auditRecordsPath: ${e.getMessage}")
        exit()
      }
      filtered = auditRecords.filter(_.logs.size != 100)

    } yield {
      filtered
        .flatMap(_.logs)
        .distinct // there are indeed duplicates
        .filterNot(_.what.eventType.contains(DELETE))
        .groupBy(_.what.id)
        .view.mapValues(_.sortBy(record => record.when.createdDate.toInstant))
        .toMap
    }
  }
}

object UnlinkPaymentsFromInvoices extends IOApp.Simple {
  println("This will unlink payments from invoices based on the provided invoice csv file.")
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
      reportLines <- ParseInvoiceCsv[IO](path)
      invoiceSvc = InvoiceService[IO](config)
      reportingLinesWithInvoices = reportLines.filter(_.success)
      docNumbers = reportingLinesWithInvoices.map(_.docNumber).distinct
      paymentService = PaymentService[IO](config)
      invoices <- docNumbers.traverse { docNumber =>
        invoiceSvc.getByDocNumber(docNumber).flatMap {
          case Some(invoice) => IO.pure(invoice)
          case None => GeneralError(s"Invoice with docNumber ${docNumber.value} not found.").raiseError[IO, Invoice]
        }
      }
      _ <- paymentService.unlinkPaymentsFromInvoices(invoices)
      _ <- docNumbers.traverse { docNumber =>
        invoiceSvc.getByDocNumber(docNumber).flatMap {
          case Some(invoice) =>
        invoice.LinkedTxn.filter(_.TxnType == TxnType.Payment).foreach { linkedTxn =>
          println(s"There are still linked payments for invoice: ${invoice.DocNumber.value}, invoice : ${invoice.Id.getOrElse("N/A")}, linked payment: ${linkedTxn.TxnId}")
        }

            IO.pure(invoice)
          case None => GeneralError(s"Invoice with docNumber ${docNumber.value} not found.").raiseError[IO, Invoice]
        }
      }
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

//object SaveAuditLogsForInvoices extends IOApp.Simple {
//
//  override def run: IO[Unit] = {
//    for {
//      config <- Config.load().liftTo[IO]
//      reportLines <- ParseInvoiceCsv[IO](Paths.get("logs/run_december_4/invoices.both_runs_filtered.csv"))
//      auditService = AuditRecordService[IO](config, new NoopInvoiceLogger)
//      invoiceIds = reportLines.flatMap(_.invoiceId) // invoiceIds are used as the auditIds
//      auditIds = invoiceIds.map(invId => AuditId(invId.value))
//      auditRecords <- auditService.getAuditRecords(AuditIds(None, auditIds), config.dateRange.upperBound).map(_._2)
//    } yield {
//      val destination = Paths.get("logs/run_december_4/all_audit_records.log")
//      println(s"Writing ${auditRecords.size} audit records to $destination")
//      auditRecords.map { auditLogs =>
//        /*val jsonString = auditLogs.asJson.noSpaces
//        Files.write(destination, jsonString.getBytes)*/
//      }
//    }
//  }
//}



