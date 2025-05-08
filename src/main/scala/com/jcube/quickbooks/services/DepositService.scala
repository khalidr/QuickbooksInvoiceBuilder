package com.jcube.quickbooks.services

import cats.effect.Async
import cats.implicits.toFunctorOps
import com.jcube.quickbooks.model.Config
import com.jcube.quickbooks.model.online.Deposit.DepositId
import com.jcube.quickbooks.model.online.{Deposit, DepositResponse, PartialDeposit}
import io.circe.syntax.EncoderOps


trait DepositService[F[_]] {
  def getDeposit(id: DepositId): F[Deposit]

  def updateDeposit(deposit: PartialDeposit): F[Deposit]
}

object DepositService {
  def apply[F[_] : Async](cfg: Config): DepositService[F] = new RestService[F] with DepositService[F] {
    override protected val config: Config = cfg

    override def getDeposit(id: DepositId): F[Deposit] = get[DepositResponse](config.depositUrl.addPath(id.value)).map(_.Deposit)

    override def updateDeposit(deposit: PartialDeposit): F[Deposit] = post[PartialDeposit, DepositResponse](deposit, config.depositUrl).map(_.Deposit)
  }
}

