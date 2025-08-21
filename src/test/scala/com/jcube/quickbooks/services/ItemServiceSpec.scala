package com.jcube.quickbooks.services

import cats.effect.IO
import com.github.blemale.scaffeine.{Cache, Scaffeine}
import com.github.tomakehurst.wiremock.client.WireMock
import com.github.tomakehurst.wiremock.client.WireMock._
import com.jcube.quickbooks.model.online.{Item, ItemResponse, ItemsResponse}
import com.jcube.quickbooks.model.{Config, IntuitResponseError}
import com.jcube.quickbooks.model.online.Item.ItemId
import com.jcube.quickbooks.services.ItemService.itemsQuery
import com.jcube.quickbooks.services.Resources.{itemsJson, singleItemJson}
import io.circe.parser
import org.scalatest.Inspectors.forAll
import sttp.model.{HeaderNames, MediaType, StatusCode, Uri}

class ItemServiceSpec extends AsyncUnitSpec with WireMockSupport {
  "ItemService" should "successfully get an Item, and update the cache" in {
    val itemId: ItemId = ItemId("320")
    val itemUrl: Uri = config.queryUrl.withParams("query" -> s"select * from Item where Id in (${itemId.value})")
    val pathSegment = itemUrl.pathSegments.toString
    val cache: Cache[ItemId, Item] = Scaffeine().build()
    wireMockServer.stubFor(
      WireMock.get(urlPathEqualTo(pathSegment))
        .willReturn(okJson(singleItemJson)))

    ItemService[IO](config, cache).get(List(itemId)).asserting { resp =>
      resp.QueryResponse.Item.size shouldBe 1
      cache.getIfPresent(itemId) should not be empty
    }
  }

  it should "successfully query multiple items and update the cache" in {
    val itemIds = List("320", "217", "445", "254").map(ItemId.apply)
    val queryUrl: Uri = config.queryUrl.withParams("query" -> s"select * from Item where Id in (${itemIds.map(id => s"'$id'").mkString(",")})")
    val pathSegment = queryUrl.pathSegments.toString
    val cache: Cache[ItemId, Item] = Scaffeine().build()
    wireMockServer.stubFor(
      WireMock.get(urlPathEqualTo(pathSegment))
        .willReturn(okJson(itemsJson)))

    ItemService[IO](config, cache).get(itemIds).asserting { resp =>
      val items = resp.QueryResponse.Item
      items.size shouldBe 4
      items.map(_.Id) should contain theSameElementsAs itemIds
      forAll(items) { item =>
        cache.getIfPresent(item.Id) should not be empty
      }
    }
  }

  it should "return an IntuitResponseError when there is a json error response" in {
    val itemId: ItemId = ItemId("321")
    val itemUrl: Uri = config.queryUrl.withParams("query" -> s"select * from Item where Id in (${itemId.value})")
    val pathSegment = itemUrl.pathSegments.toString

    val badResponse =
      """
        |{
        |    "Fault": {
        |        "Error": [
        |            {
        |                "Message": "Object Not Found",
        |                "Detail": "Object Not Found : Something you're trying to use has been made inactive. Check the fields with accounts, customers, items, vendors or employees.",
        |                "code": "610",
        |                "element": ""
        |            }
        |        ],
        |        "type": "ValidationFault"
        |    },
        |    "time": "2024-07-17T19:20:45.578-07:00"
        |}
        |""".stripMargin

    wireMockServer.stubFor(
      WireMock.get(urlPathEqualTo(pathSegment))
        .willReturn(
          aResponse()
            .withBody(badResponse)
            .withStatus(StatusCode.BadRequest.code)
            .withHeader(HeaderNames.ContentType, MediaType.ApplicationJson.toString())))

    ItemService[IO](config).get(itemId :: Nil).assertThrowsError[IntuitResponseError] { err =>
      err.getMessage should not be empty
    }

  }

  it should "return an IntuitResponseError when there is an XML error response" in {
    val itemId: ItemId = ItemId("322")
    val itemUrl: Uri = config.queryUrl.withParams("query" -> s"select * from Item where Id in ('${itemId.value}') and Active = true")
    val pathSegment = itemUrl.pathSegments.toString

    val badXmlResponse =
      """
        |<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
        |<IntuitResponse xmlns="http://schema.intuit.com/finance/v3" time="2024-07-18T12:05:11.662-07:00">
        |    <Fault type="AuthenticationFault">
        |        <Error code="100">
        |            <Message>General Authentication Error</Message>
        |            <Detail>AuthenticationErrorGeneral: SRV-110-Authentication Failure , statusCode: 401</Detail>
        |        </Error>
        |    </Fault>
        |</IntuitResponse>
        |""".stripMargin

    wireMockServer.stubFor(
      WireMock.get(urlPathEqualTo(pathSegment))
        .willReturn(
          aResponse()
            .withBody(badXmlResponse)
            .withStatus(StatusCode.Unauthorized.code)
            .withHeader(HeaderNames.ContentType, MediaType.ApplicationXml.toString())))

    val stubs = wireMockServer.getStubMappings

    ItemService[IO](config).get(List(itemId)).assertThrowsError[IntuitResponseError] { case IntuitResponseError(url, status, errors, _, requestBody, _, _) =>
      url shouldBe itemUrl
      status shouldBe StatusCode.Unauthorized
      errors should include(badXmlResponse)
      requestBody shouldBe empty
    }
  }

  it should "successfully parse a response with an empty list of Items" in {
    val itemIds = List("320", "217", "445", "254").map(ItemId.apply)
    val queryUrl: Uri = config.queryUrl.withParams("query" -> s"select * from Item where Id in (${itemIds.map(id => s"'$id'").mkString(",")})")
    val pathSegment = queryUrl.pathSegments.toString
    val cache: Cache[ItemId, Item] = Scaffeine().build()
    wireMockServer.stubFor(
      WireMock.get(urlPathEqualTo(pathSegment))
        .willReturn(okJson(
          """
            |{
            | "QueryResponse": {},
            | "time": "2024-10-08T12:55:58.227-07:00"
            |}
            |""".stripMargin)))

    ItemService[IO](config, cache).get(itemIds).asserting { response =>
      response.QueryResponse.Item shouldBe empty
    }
  }

  it should "fetch active and non-active items and add them to cache" in {
    val activeItem = ItemId("320")
    val inactiveItem = ItemId("217")
    val cachedItem = ItemId("445")
    val cache: Cache[ItemId, Item] = Scaffeine().build()

    info("item already exists in cache")
    cache.put(ItemId("445"), parser.parse(singleItemJson.replace(""""Id": "320"""", """"Id": "445"""")).value.as[ItemsResponse].value.QueryResponse.Item.head)

    info("return an active item")
    val wiremockScenario = "Query Active Items"
    wireMockServer.stubFor(
        WireMock.get(urlPathEqualTo("/query"))
          .withQueryParam("query", equalTo("select * from Item where Id in ('320','217') and Active = true"))
          .inScenario(wiremockScenario)
          .whenScenarioStateIs("Started")
          .willReturn(okJson(singleItemJson)))
      .setNewScenarioState("Active Items Done")

    info("and return an inactive item")
    wireMockServer.stubFor(
        WireMock.get(urlPathEqualTo("/query"))
          .withQueryParam("query", equalTo("select * from Item where Id in ('217') and Active = false"))
          .inScenario(wiremockScenario)
          .whenScenarioStateIs("Active Items Done")
          .willReturn(okJson(singleItemJson.replace(""""Id": "320"""", """"Id": "217""""))))
      .setNewScenarioState("Inactive Items Done")

    ItemService[IO](config, cache).get(List(activeItem, inactiveItem, cachedItem)).asserting { response =>
      response.QueryResponse.Item.size shouldBe 3
    }

  }

  "ItemService" should "work" ignore {
    val cfg = Config.load().value
    val itemService = ItemService[IO](cfg)

    {
      for {
        r1 <- itemService.get(List(ItemId("320"), ItemId("326"), ItemId("354")))
        r2 <- itemService.get(List(ItemId("326")))
      } yield (r1.QueryResponse.Item ++ r2.QueryResponse.Item).distinct
    }.asserting { r =>
      r.size shouldBe 3
    }
  }

  it should "fetch Items by category" ignore {
    val cfg = Config.load().value
    val itemService = ItemService[IO](cfg)

    for {
      items <- itemService.getByCategory(ItemId("451"))
    } yield items should not be empty
  }
}


