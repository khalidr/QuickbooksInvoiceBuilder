package com.jcube.quickbooks.services

import cats.effect.Async
import cats.implicits.toFlatMapOps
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
}
