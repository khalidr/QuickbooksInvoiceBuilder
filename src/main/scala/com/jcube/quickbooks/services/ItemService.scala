package com.jcube.quickbooks.services

import cats.effect.kernel.Async
import cats.implicits.{catsSyntaxApplicativeId, toFlatMapOps, toFunctorOps}
import com.github.blemale.scaffeine.{Cache, Scaffeine}
import com.jcube.quickbooks.model.Config
import com.jcube.quickbooks.model.online.Item.ItemId
import com.jcube.quickbooks.model.online.{Item, ItemResponse, ItemsResponse}
import com.jcube.quickbooks.services.caching.fetchFromCache
import com.softwaremill.quicklens.ModifyPimp
import io.circe.Decoder

trait ItemService[F[_]] {
  def get(ids: List[ItemId]): F[ItemsResponse]

  def update(item: Item): F[ItemResponse]
}

object ItemService {

  def apply[F[_] : Async](cfg: Config)(implicit decoder: Decoder[ItemResponse]): ItemService[F] = apply(cfg, Scaffeine().build())

  def apply[F[_] : Async](cfg: Config, cache: Cache[ItemId, Item])(implicit decoder: Decoder[ItemResponse]): ItemService[F] = new RestService[F] with ItemService[F] {
    override def config: Config = cfg

    override def get(ids: List[ItemId]): F[ItemsResponse] = {
      val foundInCache = ids.flatMap { id =>
        cache.getIfPresent(id)
      }

      val notFound = ids.diff(foundInCache)

      if (notFound.nonEmpty) {
        val url = config.queryUrl.withParams("query" -> s"select * from Item where Id in (${notFound.map(id => s"'${id.value}'").mkString(",")})")
        get[ItemsResponse](url).map { itemsResponse =>
          //add to cache
          itemsResponse.QueryResponse.Item.foreach { item =>
            cache.put(item.Id, item)
          }
          itemsResponse.modify(_.QueryResponse.Item).using(_ ++ foundInCache)
        }
      } else {
        ItemsResponse(QueryResponse = ItemsResponse.QueryResponse(foundInCache)).pure
      }
    }

    override def update(item: Item): F[ItemResponse] =
      post[Item, ItemResponse](item, cfg.itemUri)
        .flatTap { response =>
          cache.put(response.Item.Id, response.Item).pure
        }
  }
}

