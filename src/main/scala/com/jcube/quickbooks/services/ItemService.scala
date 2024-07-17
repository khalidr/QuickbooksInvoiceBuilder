package com.jcube.quickbooks.services

import cats.effect.kernel.Async
import com.jcube.quickbooks.model.Config
import com.jcube.quickbooks.model.online.ItemRecord
import com.jcube.quickbooks.model.online.ItemRecord.ItemId
import io.circe.Decoder

trait ItemService[F[_]] {
  def get(id: ItemId): F[ItemRecord]
}

object ItemService {
  def apply[F[_] : Async](cfg: Config)(implicit decoder: Decoder[ItemRecord]): ItemService[F] = new BaseRestService[F] with ItemService[F] {
    override def config: Config = cfg

    override def get(id: ItemId): F[ItemRecord] = super.get(cfg.itemUri.addPath(id.toString))
  }
}

