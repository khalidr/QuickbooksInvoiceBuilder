package com.jcube.quickbooks.services

import cats.effect.Async
import cats.implicits.{catsSyntaxApplicativeId, toFunctorOps}
import com.jcube.quickbooks.model.online.{TaxRate, TaxRateQueryResponse}
import com.jcube.quickbooks.model.{Config, TaxRateId}

trait TaxRateService[F[_]] {
  def get(taxRateIds: TaxRateId*): F[List[TaxRate]]
}

object TaxRateService {
  def apply[F[_] : Async](cfg: Config): TaxRateService[F] =
    new RestService[F] with TaxRateService[F] {
      override protected def config: Config = cfg

      override def get(taxRateIds: TaxRateId*): F[List[TaxRate]] = {
        if (taxRateIds.isEmpty)
          List.empty[TaxRate].pure
        else {
          val uri = config.queryUrl.withParams("query" -> s"select * from TaxRate where Id in (${taxRateIds.distinct.map(r => s"""'$r'""").mkString(",")})")
          get[TaxRateQueryResponse](uri).map {
            _.QueryResponse.TaxRate
          }
        }
      }
    }
}
