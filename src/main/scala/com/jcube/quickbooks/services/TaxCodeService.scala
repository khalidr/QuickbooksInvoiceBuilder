package com.jcube.quickbooks.services

import cats.effect.Async
import cats.implicits.toFunctorOps
import com.github.blemale.scaffeine.{Cache, Scaffeine}
import com.jcube.quickbooks.model.{Config, TaxCodeId}
import com.jcube.quickbooks.model.online.TaxCode
import com.jcube.quickbooks.services.caching.cacheAwareGet

trait TaxCodeService[F[_]] {
  def get(id: TaxCodeId): F[Option[TaxCode]]
}

object TaxCodeService {

  def apply[F[_] : Async](cfg: Config): TaxCodeService[F] = TaxCodeService(cfg, Scaffeine().build())

  def apply[F[_] : Async](cfg: Config, cache: Cache[TaxCodeId, TaxCode]): TaxCodeService[F] = new RestService[F] with TaxCodeService[F] {
    override protected def config: Config = cfg

    override def get(id: TaxCodeId): F[Option[TaxCode]] =
      cacheAwareGet[F, TaxCode, TaxCodeId](List(id), cache, getTaxCode, _.Id).map(_.headOption)

    private def getTaxCode(codeId: List[TaxCodeId]) =
      get[TaxCode.Response](cfg.queryUrl.withParams("query" -> s"select * from TaxCode where Id = '${codeId.head.value}'"))
        .map {
          _.QueryResponse.TaxCode
        }
  }
}
