package com.jcube.quickbooks.services

import cats.effect.Async
import cats.implicits.toFunctorOps
import com.jcube.quickbooks.model.{Config, TaxCodeId}
import com.jcube.quickbooks.model.online.TaxCode

trait TaxCodeService[F[_]] {
  def get(id: TaxCodeId): F[Option[TaxCode]]
}

object TaxCodeService {
  def apply[F[_] : Async](cfg: Config): TaxCodeService[F] = new RestService[F] with TaxCodeService[F] {
    override protected def config: Config = cfg

    override def get(id: TaxCodeId): F[Option[TaxCode]] =
      get[TaxCode.Response](cfg.queryUrl.withParams("query" -> s"select * from TaxCode where Id = '${id.value}'"))
        .map {
          _.QueryResponse.TaxCode.headOption
        }
  }
}
