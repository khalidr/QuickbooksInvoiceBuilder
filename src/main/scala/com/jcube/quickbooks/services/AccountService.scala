package com.jcube.quickbooks.services

import cats.effect.Async
import com.github.blemale.scaffeine.{Cache, Scaffeine}
import com.jcube.quickbooks.model.Account.AccountId
import com.jcube.quickbooks.model.{AccountResponse, Config}
import com.jcube.quickbooks.services.caching.fetchFromCache
import io.circe.Decoder

trait AccountService[F[_]] {
  def get(id: AccountId): F[AccountResponse]
}

object AccountService {

  implicit private val cache: Cache[AccountId, AccountResponse] = Scaffeine().build[AccountId, AccountResponse]()

  def apply[F[_] : Async](cfg: Config)
                         (implicit decoder: Decoder[AccountResponse]): AccountService[F] =
    new RestService[F] with AccountService[F] {

      override def config: Config = cfg

      override def get(id: AccountId): F[AccountResponse] = fetchFromCache(id, super.get(config.accountUri.addPath(id.toString)))
    }
}
