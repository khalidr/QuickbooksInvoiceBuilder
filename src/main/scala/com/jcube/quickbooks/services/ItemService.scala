package com.jcube.quickbooks.services

import cats.effect.kernel.Async
import cats.implicits.{catsSyntaxApplicativeId, catsSyntaxOptionId, toFlatMapOps, toFunctorOps}
import com.github.blemale.scaffeine.{Cache, Scaffeine}
import com.jcube.quickbooks.model.Config
import com.jcube.quickbooks.model.online.Item.ItemId
import com.jcube.quickbooks.model.online.{Item, ItemResponse, ItemsResponse}
import com.softwaremill.quicklens.ModifyPimp
import io.circe.Decoder

trait ItemService[F[_]] {
  def get(ids: List[ItemId]): F[ItemsResponse]

  def update(item: Item): F[ItemResponse]

  def getByCategory(itemId: ItemId): F[List[Item]]
}

object ItemService {

  private val MinorVersion = "4"

  def apply[F[x_] : Async](cfg: Config)(implicit decoder: Decoder[ItemResponse]): ItemService[F] = apply(cfg, Scaffeine().build())

  def apply[F[_] : Async](cfg: Config, cache: Cache[ItemId, Item])(implicit decoder: Decoder[ItemResponse]): ItemService[F] = new RestService[F] with ItemService[F] {
    override def config: Config = cfg

    override def get(ids: List[ItemId]): F[ItemsResponse] = {
      val distinctIds = ids.distinct
      val foundInCache = distinctIds.flatMap { id =>
        cache.getIfPresent(id)
      }

      val notInCache = distinctIds.diff(foundInCache.map(_.Id))

      if (notInCache.nonEmpty) {
        val activeItemsQuery = itemsQuery(notInCache, active = true)
        val url = config.queryUrl.withParams("query" -> activeItemsQuery, "minorversion"-> MinorVersion)

        for {
          activeItemsResponse <- get[ItemsResponse](url)
          activeItemIds = activeItemsResponse.QueryResponse.Item.map(_.Id)
          notActiveIds = notInCache diff activeItemIds
          nonActiveItemsResponse <-  if(notActiveIds.nonEmpty) {
            val nonActiveItemsQuery = itemsQuery(notActiveIds, active = false)
            get[ItemsResponse](url.withParams("query" -> nonActiveItemsQuery, "minorversion"->  MinorVersion)).map(_.some)
          } else Option.empty.pure
        } yield {
          val nonActiveItems = nonActiveItemsResponse.toList.flatMap(_.QueryResponse.Item)
          (activeItemsResponse.QueryResponse.Item ++ nonActiveItems).foreach { item =>
            cache.put(item.Id, item)
          }

          activeItemsResponse.modify(_.QueryResponse.Item).using(_ ++ foundInCache ++ nonActiveItems)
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

    override def getByCategory(itemId: ItemId): F[List[Item]] = {
      val url = config.queryUrl.withParams("query" -> s"SELECT * FROM Item WHERE ParentRef = '${itemId.value}'")
      get[ItemsResponse](url).map(_.QueryResponse.Item)
    }
  }

  def itemsQuery(ids: List[ItemId], active: Boolean): String =
    s"select * from Item where Id in (${ids.map(id => s"'${id.value}'").mkString(",")}) and Active = $active"

}

