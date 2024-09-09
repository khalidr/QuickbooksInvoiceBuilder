package com.jcube.quickbooks.services

import cats.effect.Async
import cats.implicits.{catsSyntaxApplicativeId, toFlatMapOps}
import com.github.blemale.scaffeine.Scaffeine
import com.jcube.quickbooks.model.Account.AccountId
import com.jcube.quickbooks.model.{AccountResponse, Config}
import io.circe.Decoder

trait AccountService[F[_]] {
  def get(id: AccountId): F[AccountResponse]
}

object AccountService {

  def apply[F[_] : Async](cfg: Config)
                         (implicit decoder: Decoder[AccountResponse]): AccountService[F] =
    new RestService[F] with AccountService[F] {
      //private val cache = Scaffeine().build[AccountId, AccountResponse]()

      override def config: Config = cfg

      override def get(id: AccountId): F[AccountResponse] = super.get(config.accountUri.addPath(id.toString))
        /*cache.getIfPresent(id).map(_.pure).getOrElse {
          val resultF = super.get(config.accountUri.addPath(id.toString))
          resultF.flatTap {result =>
            cache.put(id, result)
            ().pure
          }
        }*/
    }
}
