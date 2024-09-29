package com.jcube.quickbooks.services

import cats.effect.IO
import com.github.blemale.scaffeine.{Cache, Scaffeine}
import com.github.tomakehurst.wiremock.client.WireMock
import com.github.tomakehurst.wiremock.client.WireMock.{aResponse, okJson, urlPathEqualTo}
import com.jcube.quickbooks.model.online.Item
import com.jcube.quickbooks.model.{Config, IntuitResponseError}
import com.jcube.quickbooks.model.online.Item.ItemId
import com.jcube.quickbooks.services.Resources.{itemsJson, singleItemJson}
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
    val itemUrl: Uri = config.queryUrl.withParams("query" -> s"select * from Item where Id in ('${itemId.value}')")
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


  "ItemService" should "work" ignore {
    val cfg = Config.load().value
    val itemService = ItemService[IO](cfg)

    itemService.get(List(ItemId("320"), ItemId("326"), ItemId("354"))).asserting { r =>
      r.QueryResponse.Item.size shouldBe 3
    }
  }
}

