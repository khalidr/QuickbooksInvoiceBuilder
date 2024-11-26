package com.jcube.quickbooks.services

import cats.MonadThrow
import cats.effect.Async
import cats.implicits.{catsSyntaxApplicativeId, toFlatMapOps, toFunctorOps}
import com.github.blemale.scaffeine.Cache

object caching {
  def fetchFromCache[F[_] : Async, K, V](key: K, ifNotFound: => F[V])(implicit cache: Cache[K, V]): F[V] =
    Async[F].delay(cache.getIfPresent(key)).flatMap {
      case Some(value) =>
        // Cache hit: return the value
        Async[F].pure(value)

      case None =>
        // Cache miss: compute the value, then insert into cache
        ifNotFound.flatTap { result =>
          Async[F].delay {
            cache.put(key, result)
          }
        }
    }

  def cacheAwareGet[M[_] : MonadThrow, T, ID](ids: List[ID], cache: Cache[ID, T], getFn: List[ID] => M[List[T]], idFn: T => ID): M[List[T]] = {
    if (ids.isEmpty)
      List.empty[T].pure[M]
    else {
      val distinctTaxRateIds = ids.distinct
      val foundInCache = cache.getAllPresent(distinctTaxRateIds).values.toList
      val notFoundInCache = distinctTaxRateIds diff foundInCache.map(idFn)

      if (notFoundInCache.nonEmpty) {
        getFn(notFoundInCache)
          .map { resp =>
            resp.foreach { tr =>
              cache.put(idFn(tr), tr)
            }
            resp
          }
      }
      else
        foundInCache.pure
    }
  }
}
