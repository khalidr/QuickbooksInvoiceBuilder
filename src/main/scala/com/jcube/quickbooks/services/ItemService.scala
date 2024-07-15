package com.jcube.quickbooks.services

import cats.effect.kernel.Async
import com.jcube.quickbooks.model.Config
import com.jcube.quickbooks.model.online.ItemRecord.ItemId
import com.jcube.quickbooks.model.online.ItemRecord
import io.circe.Decoder
import sttp.model.Uri

trait ItemService[F[_]] extends RestService[F, ItemRecord, ItemId] {
  override def baseUrl: Uri = config.itemUri
}

object ItemService {
  def apply[F[_] : Async](cfg: Config)(implicit decoder: Decoder[ItemRecord]): ItemService[F] = new ItemService[F] {
    override def config: Config = cfg
  }
}

