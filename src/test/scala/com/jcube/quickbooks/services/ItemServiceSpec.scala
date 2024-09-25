package com.jcube.quickbooks.services

import cats.effect.IO
import com.github.tomakehurst.wiremock.client.WireMock
import com.github.tomakehurst.wiremock.client.WireMock.{aResponse, okJson, urlPathEqualTo}
import com.jcube.quickbooks.model.IntuitResponseError
import com.jcube.quickbooks.model.online.Item.ItemId
import com.jcube.quickbooks.services.Resources.singleItemJson
import sttp.model.{HeaderNames, MediaType, StatusCode, Uri}

class ItemServiceSpec extends AsyncUnitSpec with WireMockSupport {
  lazy private val itemBaseUri = config.itemUri


  "ItemService" should "successfully get an Item" in {
    val itemId: ItemId = ItemId("320")
    val itemUrl: Uri = itemBaseUri.addPath(itemId.value)
    val pathSegment = itemUrl.pathSegments.toString
    wireMockServer.stubFor(
      WireMock.get(urlPathEqualTo(pathSegment))
        .willReturn(okJson(singleItemJson)))

    ItemService[IO](config).get(itemId).asserting { resp =>
      resp.Item.FullyQualifiedName should not be empty
    }
  }

  it should "return an IntuitResponseError when there is a json error response" in {
    val itemId: ItemId = ItemId("321")
    val itemUrl: Uri = itemBaseUri.addPath(itemId.value)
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

    ItemService[IO](config).get(itemId).assertThrowsError[IntuitResponseError] { err =>
      err.getMessage should not be empty
    }

  }

  it should "return an IntuitResponseError when there is an XML error response" in {
    val itemId: ItemId = ItemId("322")
    val itemUrl: Uri = itemBaseUri.addPath(itemId.value)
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

    ItemService[IO](config).get(itemId).assertThrowsError[IntuitResponseError] { case IntuitResponseError(url, status, errors, _, requestBody, _) =>
      url shouldBe itemUrl
      status shouldBe StatusCode.Unauthorized
      errors should include(badXmlResponse)
      requestBody shouldBe empty
    }
  }


  "ItemService" should "work" ignore {

    val itemService = ItemService[IO](config)

    itemService.get(ItemId("320")).asserting { r => r.Item.FullyQualifiedName should not be empty }
  }

  /*trait Context {
    def setup() = {
      val itemId: ItemId = ItemId("320")
      wireMockServer.stubFor(
        WireMock.get(urlEqualTo(config.itemUri.addPath(itemId.value).toString()))
          .willReturn(okJson(singleItemJson))
      )
    }
  }*/
}

