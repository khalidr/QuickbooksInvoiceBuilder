package com.jcube.quickbooks

import cats.effect.{IO, IOApp}
import cats.implicits.catsSyntaxApplicativeId
import cats.syntax.either._
import com.jcube.quickbooks.model.Config
import com.jcube.quickbooks.model.online.Invoice.DocNumber
import com.jcube.quickbooks.services.{BatchItemsService, InvoiceService}
import org.typelevel.log4cats.slf4j.Slf4jLogger

import java.nio.file.Paths
import scala.io.Source
import scala.sys.exit
import scala.util.Using

object BulkInvoiceDelete extends IOApp.Simple {
  private val logger = Slf4jLogger.getLogger[IO]

  override def run: IO[Unit] = {

    println("Enter docNumbers file path:")
    val pathStr = scala.io.StdIn.readLine()
    val path = Paths.get(pathStr)

    if (!path.toFile.exists()) {
      println(s"file $path does not exist")
      exit()
    }

    for {
      config <- Config.load().liftTo[IO]
      invoiceSvc = InvoiceService[IO](config)
      batchService = BatchItemsService[IO](config, invoiceSvc)
      docNumbers <- Using.resource(Source.fromFile(path.toFile)) { source =>
        source.getLines().toList.map {
          DocNumber.apply
        }
      }.pure[IO]
      response <- batchService.deleteInvoices(docNumbers)
    } yield logger.info(s"Bulk response ${response.spaces2}") >> IO.unit
  }
}
