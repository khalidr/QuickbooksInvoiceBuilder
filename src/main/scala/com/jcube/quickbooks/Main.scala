package com.jcube.quickbooks

import cats.Parallel
import cats.effect.kernel.Async
import cats.effect.std.Semaphore
import cats.effect.{IO, IOApp}
import cats.implicits.{catsSyntaxApplicativeError, catsSyntaxApplicativeErrorId, catsSyntaxApplicativeId, catsSyntaxApplyOps, catsSyntaxFlatMapOps, catsSyntaxOptionId, catsSyntaxParallelTraverse1, toFlatMapOps, toFunctorOps, toTraverseOps}
import cats.syntax.either._
import com.jcube.quickbooks.Prompts.readDryRunOption
import com.jcube.quickbooks.model.audit.AuditRecord
import com.jcube.quickbooks.model.audit.AuditRequest.DateRange
import com.jcube.quickbooks.model.audit.AuditRequest.EventType.DELETE
import com.jcube.quickbooks.model.audit.Transaction.CustomerId
import com.jcube.quickbooks.model.audit.What.AuditId
import com.jcube.quickbooks.model.online.Invoice.DocNumber
import com.jcube.quickbooks.model.online.Payment.PaymentId
import com.jcube.quickbooks.model.online.{Invoice, InvoiceWithAuditId, TxnType}
import com.jcube.quickbooks.model.{AppError, Config, GeneralError}
import com.jcube.quickbooks.reporting.ParseInvoiceCsv.InvoiceReportLine
import com.jcube.quickbooks.reporting.{CompareInvoicesCsvLogger, DeleteInvoicesCsvLogger, InvoiceCsvLogger, LoadAuditRecords, ParseInvoiceCsv, PaymentLinkerCsvLogger}
import com.jcube.quickbooks.services.{AccountService, AuditRecordService, InvoiceETL, InvoiceService, Invoices, ItemService, PaymentLinker, PaymentService, TaxCodeService, TaxRateService, UnappliedPaymentsProvider}
import com.jcube.quickbooks.syntax.traversableSyntax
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

object FromInvoiceCsv extends IOApp.Simple with BaseMain {

  println("Enter invoice csv file path:")
  private val pathStr = scala.io.StdIn.readLine()
  private val path = Paths.get(pathStr)

  if (!path.toFile.exists()) {
    println(s"file $path does not exist")
    exit()
  }

  println("Run in DryRun mode? (y/n)")
  private val dryRun = readDryRunOption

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
      _ <- InvoiceETL.forInvoiceCsvFile(path, config, itemSvc, accountSvc, invoiceSvc, taxCodeService, taxRateService, auditService, csvLogger, None, dryRun).run()
    } yield ()
}

object LinkPaymentsMain extends IOApp.Simple with BaseMain {
  println("This program will link payments to invoices based on the invoice csv file provided.")
  println("Enter invoice csv file path <press enter for the default> :")


  private val pathStr = scala.io.StdIn.readLine()
  val path: Path = Prompts.restoredInvoicesPath(pathStr)

  if (!path.toFile.exists()) {
    println(s"file $path does not exist")
    exit()
  }

  println("Enter customer Id to filter <press enter to process all>:")
  private val maybeCustomerId = Option(scala.io.StdIn.readLine())

  println("Enter Year to filter <press enter to process all>:")
  private val maybeYear = Option(scala.io.StdIn.readLine())

  println("Enter the path to the audit records json file <press enter to accept default location>:")
  private val jsonPathStr = scala.io.StdIn.readLine()
  private val auditRecordsJson: Path = if (jsonPathStr.trim.isEmpty || jsonPathStr.trim.isBlank) Paths.get("logs/auditlog_json.txt") else Paths.get(jsonPathStr)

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
  private val dryRun = readDryRunOption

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
      invoiceReportLines = reportLinesFilterdByDocNumbers.distinctBy(_.auditId).filter(_.success)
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

          invoiceReportLines.parTraverse { line =>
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
      _ <- if (linkUsingAuditRecords) paymentLinker.linkPaymentsToInvoicesUsingAuditRecord(invoicesWithAuditIdsByDate) else paymentLinker.linkPaymentsToInvoicesUsingBalanceAmount(invoicesWithAuditIds)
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

object CompareInvoices extends IOApp.Simple with BaseMain{
  println("This will compare non-restored invoices that have the same DocNumber (minus the 'R' prefix) as restored invoices.")
  println("Enter invoice csv file path <or press enter to accept the default> :")
  private val pathStr = scala.io.StdIn.readLine()
  private val path = Prompts.restoredInvoicesPath(pathStr)

  println("Enter Year to filter <press enter to process all>:")
  private val maybeYear = Option(scala.io.StdIn.readLine())

  private def getCsvLogger[F[_] : Async] = CompareInvoicesCsvLogger[F]()

  override def run: IO[Unit] =
    for {
      config <- Config.load().liftTo[IO]
      logger = getLogger[IO]
      reportLines <- ParseInvoiceCsv[IO](path)
      invoiceSvc = InvoiceService[IO](config)
      reportingLinesWithInvoices = reportLines.filter(_.success).distinctBy(_.docNumber)
      _ <- logger.debug(s"Total restored doc Numbers in the csv file: ${reportingLinesWithInvoices.size}")
      source = Source.fromFile("./logs/remove_nexodus_invoices/ignore_docNums.txt")
      ignoreDocNumbers = Using.resource(source) {
        _.getLines().toList.map(_.trim).filter(_.nonEmpty).map(Invoice.DocNumber(_))
      }
      docNumbers = reportingLinesWithInvoices.map(_.docNumber).distinct.filterNot(docNum => ignoreDocNumbers.contains(docNum))
      _ <- logger.info(s"Number of restored doc numbers after docNumber exclusions: ${docNumbers.size}")
      csvLogger = getCsvLogger[IO]
      listOfInvoices <- invoiceSvc.fetchInvoicesByDoc(docNumbers, invoiceSvc, csvLogger.logFailure)
      filteredByYear = {
        maybeYear match {
          case Some(year) if year.nonEmpty =>
            listOfInvoices.filter { case Invoices(_, toDelete) =>
              toDelete.TxnDate.exists(date => date.getYear == year.toInt)
            }
          case _ => listOfInvoices
        }
      }
      _ <- logger.info(s"Number of restored doc numbers after filter by year ${filteredByYear.size}")
      withConflictingAmounts = filteredByYear.filter { case Invoices(restored, toDelete) =>
        restored.Balance != toDelete.Balance
      }
      _ <- logger.info(s"Total restored invoices with conflicting amounts: ${withConflictingAmounts.size}")
      _ <- withConflictingAmounts.traverse { case Invoices(restored, toDelete) =>
        logger.info(s"Restored invoice ${restored.DocNumber.value} (${restored.Id.getOrElse("N/A")}) has balance ${restored.Balance} but non-restored invoice (${toDelete.Id.getOrElse("N/A")}) has balance ${toDelete.Balance}") >>
          csvLogger.log(restored, toDelete)
      }
    } yield ()
}

//Remove the invalid invoices that have a restored counterpart in the system
object RemoveInvalidInvoices extends IOApp.Simple with BaseMain {
  println("This will remove non-restored invoices that have the same DocNumber (minus the 'R' prefix) as restored invoices.")
  println("Enter invoice csv file path <or press enter to accept the default> :")
  private val pathStr = scala.io.StdIn.readLine()
  private val path = Prompts.restoredInvoicesPath(pathStr)

  println("Enter Year to filter <press enter to process all>:")
  private val maybeYear = Option(scala.io.StdIn.readLine())

  private val dryRun = readDryRunOption

  override def run: IO[Unit] =
    for {
      config <- Config.load().liftTo[IO]
      logger = getLogger[IO]
      reportLines <- ParseInvoiceCsv[IO](path)
      invoiceSvc = InvoiceService[IO](config)
      reportingLinesWithInvoices = reportLines.filter(_.success).distinctBy(_.docNumber)
      _ <- logger.debug(s"Total restored invoices in the csv file: ${reportingLinesWithInvoices.size}")
      source = Source.fromFile("./logs/remove_nexodus_invoices/ignore_docNums.txt")
      ignoreDocNumbers = Using.resource(source) {
        _.getLines().toList.map(_.trim).filter(_.nonEmpty).map(Invoice.DocNumber(_))
      }
      docNumbers = reportingLinesWithInvoices.map(line => line.docNumber).distinct.filterNot(docNum => ignoreDocNumbers.contains(docNum))
      _ <- logger.debug(s"Total restored invoices to process (excluding ignored ones): ${docNumbers.size}")
      csvLogger = getCsvLogger[IO]
      listOfInvoices <- invoiceSvc.fetchInvoicesByDoc(docNumbers, invoiceSvc, csvLogger.logFailure(_, dryRun, _))
      filteredByYear = {
        maybeYear match {
          case Some(year) if year.nonEmpty =>
            listOfInvoices.filter { case Invoices(_, toDelete) =>
              toDelete.TxnDate.exists(date => date.getYear == year.toInt)
            }
          case _ => listOfInvoices
        }
      }
      _ <- filteredByYear.traverse { case invs@Invoices(_, toDelete) =>
        removeInvoiceAndPayments(invs, invoiceSvc, PaymentService[IO](config), dryRun, logger)
          .flatTap(_ => csvLogger.log(invs, dryRun))
          .handleErrorWith { err =>
            logger.error(err)(s"Error removing invoice ${toDelete.DocNumber.value}") >>
              csvLogger.logFailure(invs, dryRun, err)
          }
      }
    } yield ()

  /**
   *
   * Fetch both restored and invoice to delete
   */
  /*private def fetchInvoicesByDoc[F[_] : Async : Parallel](docNumbers: List[DocNumber], invoiceService: InvoiceService[F], csvLogger: DeleteInvoicesCsvLogger[F], logger: Logger[F]): F[List[Invoices]] = {
    def fetch(restoredDocNumber: DocNumber) = {
      val docNumberToDelete = restoredDocNumber.withoutMarker
      for {
        maybeRestored <- invoiceService.getByDocNumber(restoredDocNumber)
        maybeToDelete <- invoiceService.getByDocNumber(docNumberToDelete)
        restored <- maybeRestored.map(_.pure).getOrElse(GeneralError(s"Invoice with docNumber ${restoredDocNumber.value} was not found").raiseError)
        toDelete <- maybeToDelete.map(_.pure).getOrElse(GeneralError(s"Invoice with docNumber ${docNumberToDelete.value} was not found").raiseError)
      } yield Invoices(restored = restored, toDelete = toDelete)
    }

    docNumbers.safeParTraverse(3) { restoredDocNum =>
      fetch(restoredDocNum).map(_.some)
        .recoverWith {
          case err => logger.warn(err)(s"Error getting fetching invoices by docNum $restoredDocNum") >> csvLogger.logFailure(restoredDocNum, dryRun, err) >> Option.empty[Invoices].pure
        }
    }.map(_.flatten)
  }*/

  private def getCsvLogger[F[_] : Async] = DeleteInvoicesCsvLogger[F]()

  // note: we should only remove invoice if all payments are successfully removed first
  private def removeInvoiceAndPayments[F[_] : Parallel : Async](invoices: Invoices,
                                                                invoiceSvc: InvoiceService[F],
                                                                paymentService: PaymentService[F],
                                                                dryRun: Boolean,
                                                                logger: Logger[F]): F[Unit] = {
    for {
      paymentsToDelete <- {
        val paymentIds = invoices.toDelete.LinkedTxn.filter(_.TxnType == TxnType.Payment).map(_.TxnId).map(PaymentId.apply)
        paymentService.get(paymentIds)
      }
      paymentDeletionResults <- paymentsToDelete.safeParTraverse(3) { payment =>
        val toAttempt = (if (dryRun) ().pure else paymentService.delete(payment)) <* logger.info(s"Removed payment ${payment.Id} for invoice ${invoices.toDelete.DocNumber.value}.")

        toAttempt.attempt.map {
          case Right(_) => payment.Id.asRight[(AppError, PaymentId)]
          case Left(err) => (err, payment.Id).asLeft[PaymentId]
        }
      }
      _ <- {
        if(paymentsToDelete.isEmpty || paymentDeletionResults.forall(_.isRight)) //if all payments were successfully removed (or there were none)
          invoices.toDelete.Id match {
            case Some(id) => {
              if (dryRun) ().pure else invoiceSvc.delete(invoices.toDelete)
            } <* logger.info(s"Removed invoice Id $id DocNum: ${invoices.toDelete.DocNumber.value}.")
            case None => GeneralError(s"Invoice ID is empty for invoice ${invoices.toDelete.DocNumber.value}").raiseError[F, Unit] //almost guaranteed to not happen
          }
        else {
          val msg = paymentDeletionResults.flatMap(_.swap.toOption.toList).map { case (err, paymentId) => s"PaymentId: ${paymentId.value} Error: ${err.getMessage}" }.mkString("; ")
            GeneralError(s"Not removing invoice ${invoices.toDelete.DocNumber.value}. Payment deletion failure: $msg").raiseError[F, Unit]
        }
      }
    } yield ()
  }

}

object UnlinkPaymentsFromInvoices extends IOApp.Simple with BaseMain {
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
      docNumbers = reportingLinesWithInvoices.map(_.docNumber.withoutMarker).distinct
      paymentService = PaymentService[IO](config)
      logger = getLogger[IO]
      invoices <- loadInvoicesByDocNumber(docNumbers, invoiceSvc, logger, (_, _) => IO.unit)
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

trait BaseMain {
  def loadInvoicesByDocNumber[F[_] : Async : Parallel](docNumbers: List[DocNumber], invoiceSvc: InvoiceService[F], logger: Logger[F], csvLoggerErrorFn: (DocNumber, Throwable) => F[Unit]): F[List[Invoice]] =
    docNumbers.safeParTraverse(4) { docNumber =>
      invoiceSvc.getByDocNumber(docNumber).recoverWith {
        case err => logger.warn(err)(s"Error getting invoice with DocNumber $docNumber") >> csvLoggerErrorFn(docNumber, err) >> Option.empty[Invoice].pure
      }
    }.map(_.flatten)

  def getLogger[F[_] : Async]: Logger[F] = Slf4jLogger.getLogger[F]
}

object Prompts {
  private val DefaultRestoredInvoicesPath = "logs/run_december_4/invoices.all_restored.csv"

  def restoredInvoicesPath(pathStr: String): Path = {
    val path = Paths.get(if (pathStr.isBlank) DefaultRestoredInvoicesPath else pathStr)

    if (!path.toFile.exists()) {
      println(s"file $path does not exist")
      exit()
    }

    path
  }

  def readDryRunOption: Boolean = {
    println("Run in DryRun mode? (y/n)")
    val input = scala.io.StdIn.readLine().trim.toLowerCase
    input match {
      case "y" | "yes" => true
      case "n" | "no" => false
      case other =>
        println(s"Invalid input. $other")
        exit()
    }
  }
}


