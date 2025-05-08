package com.jcube.quickbooks.reporting

import cats.effect.Async
import com.jcube.quickbooks.model.online.Deposit
import com.jcube.quickbooks.model.online.Payment.PaymentId
import com.jcube.quickbooks.reporting.DepositLogger.{CsvFilePath, Header}
import io.circe.syntax.EncoderOps
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger

import java.nio.file.{Path, Paths}

class DepositLogger[F[_] : Async](logger: Logger[F]) extends CsvLogger {
  writeHeader(CsvFilePath, Header)

  def log(paymentId: PaymentId, deposit: Deposit): F[Unit] = {
    val csvLine = s"${paymentId.value},${deposit.Id.value},$now,${deposit.asJson.noSpaces}"
    logger.debug(csvLine)
  }
}

object DepositLogger {
  def apply[F[_] : Async](): DepositLogger[F] = {
    val logger = Slf4jLogger.getLogger[F]
    new DepositLogger[F](logger)
  }

  val Header = "PaymentId,DepositId,timestamp,Json"
  val CsvFilePath: Path = Paths.get("logs/deposits_backup.csv")
}
