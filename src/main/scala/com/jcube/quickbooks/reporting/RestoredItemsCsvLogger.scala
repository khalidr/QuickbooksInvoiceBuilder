package com.jcube.quickbooks.reporting

import cats.effect.kernel.Async
import com.jcube.quickbooks.model.online.Item.ItemId
import com.jcube.quickbooks.reporting.RestoredItemsCsvLogger.{CsvPath, Header}
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger

import java.nio.file.{Path, Paths}

class RestoredItemsCsvLogger[F[_] : Async](logger: Logger[F]) extends CsvLogger {
  writeHeader(CsvPath, Header)

  def logItem(itemId: ItemId, itemName: String): F[Unit] =
    logger.debug(s"${itemId.value},$itemName,$now")
}

object RestoredItemsCsvLogger {
  val Header: String = "ItemId,ItemName,Date"
  val CsvPath: Path = Paths.get("logs/restored-items.csv")

  def create[F[_]: Async](): RestoredItemsCsvLogger[F]= {
    val logger = Slf4jLogger.getLogger
    new RestoredItemsCsvLogger[F](logger)
  }
}
