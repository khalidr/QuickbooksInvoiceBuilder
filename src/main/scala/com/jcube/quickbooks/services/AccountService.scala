package com.jcube.quickbooks.services

import cats.effect.Async
import com.jcube.quickbooks.model.Account.AccountId
import com.jcube.quickbooks.model.{AccountRecord, Config}
import io.circe.Decoder

trait AccountService[F[_]] {
  def get(id: AccountId): F[AccountRecord]
}

object AccountService {
  def apply[F[_] : Async](cfg: Config)
                         (implicit decoder: Decoder[AccountRecord]): AccountService[F] =
    new BaseRestService[F] with AccountService[F] {
      override def config: Config = cfg

      override def get(id: AccountId): F[AccountRecord] = super.get(config.accountUri.addPath(id.toString))
    }
}
