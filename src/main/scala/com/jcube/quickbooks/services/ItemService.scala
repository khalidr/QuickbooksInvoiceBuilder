package com.jcube.quickbooks.services

import cats.effect.kernel.Async
import com.github.blemale.scaffeine.{Cache, Scaffeine}
import com.jcube.quickbooks.model.Config
import com.jcube.quickbooks.model.online.ItemResponse
import com.jcube.quickbooks.model.online.ItemResponse.ItemId
import com.jcube.quickbooks.services.caching.fetchFromCache
import io.circe.Decoder

trait ItemService[F[_]] {
  def get(id: ItemId): F[ItemResponse]
}

object ItemService {
  implicit private val cache: Cache[ItemId, ItemResponse] = Scaffeine().build()

  def apply[F[_] : Async](cfg: Config)(implicit decoder: Decoder[ItemResponse]): ItemService[F] = new RestService[F] with ItemService[F] {
    override def config: Config = cfg

    override def get(id: ItemId): F[ItemResponse] = fetchFromCache(id, super.get(cfg.itemUri.addPath(id.toString)))
  }
}

