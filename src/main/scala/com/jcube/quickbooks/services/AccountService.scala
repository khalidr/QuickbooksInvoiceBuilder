package com.jcube.quickbooks.services

import cats.effect.Async
import cats.implicits.{catsSyntaxApplicativeId, toFlatMapOps, toFunctorOps}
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
      private val cacheF = Async[F].delay(Scaffeine().build[AccountId, AccountResponse]())

      override def config: Config = cfg

      override def get(id: AccountId): F[AccountResponse] = {super.get(config.accountUri.addPath(id.toString))
/*        for {
          cache <- cacheF
          value <- Async[F].delay(cache.getIfPresent(id)).flatMap {
            case Some(value) => Async[F].pure(value) // Return value from cache
            case None =>
              // Compute value if not in cache, store it, and return it
              super.get(config.accountUri.addPath(id.toString)).flatMap { result =>
                Async[F].delay(cache.put(id, result)).as(result)
              }
          }
        } yield value*/
      }
    }
}
