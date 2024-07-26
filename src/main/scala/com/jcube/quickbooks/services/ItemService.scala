package com.jcube.quickbooks.services

import cats.effect.kernel.Async
import com.jcube.quickbooks.model.Config
import com.jcube.quickbooks.model.online.ItemResponse
import com.jcube.quickbooks.model.online.ItemResponse.ItemId
import io.circe.Decoder

trait ItemService[F[_]] {
  def get(id: ItemId): F[ItemResponse]
}

object ItemService {
  def apply[F[_] : Async](cfg: Config)(implicit decoder: Decoder[ItemResponse]): ItemService[F] = new RestService[F] with ItemService[F] {
    override def config: Config = cfg

    override def get(id: ItemId): F[ItemResponse] = super.get(cfg.itemUri.addPath(id.toString))
  }
}

