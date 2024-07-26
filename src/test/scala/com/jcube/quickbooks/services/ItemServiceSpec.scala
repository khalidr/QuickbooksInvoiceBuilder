package com.jcube.quickbooks.services

import cats.effect.IO
import com.jcube.quickbooks.model.online.ItemResponse
import com.jcube.quickbooks.model.Config.{Auth, Cookie}
import com.typesafe.config.ConfigFactory
import org.scalatest.EitherValues
import org.scalatest.flatspec.{AnyFlatSpec, AsyncFlatSpec}
import sttp.model.{Header, HeaderNames, Headers, MediaType, StatusCode, Uri}

import scala.io.Source
import cats.effect.instances._
import cats.effect.testing.scalatest.AsyncIOSpec
import com.github.tomakehurst.wiremock.client.WireMock
import com.github.tomakehurst.wiremock.client.WireMock.{aResponse, okJson, urlEqualTo, urlPathEqualTo, urlPathMatching}
import com.jcube.quickbooks.model.{AppError, Config, IntuitResponseError}
import com.jcube.quickbooks.model.online.ItemResponse.ItemId
import com.jcube.quickbooks.services.Resources.singleItemJson
import io.circe.generic.auto.exportDecoder
import org.scalatest.matchers.should.Matchers

import scala.concurrent.Future

class ItemServiceSpec extends AsyncUnitSpec with WireMockSupport {
  private val itemBaseUri = config.itemUri
  private val itemId: ItemId = ItemId("320")
  private val itemUrl: Uri = itemBaseUri.addPath(itemId.value)
  private val pathSegment = itemUrl.pathSegments.toString

  "ItemService" should "successfully get an Item" in {

    wireMockServer.stubFor(
      WireMock.get(urlPathEqualTo(pathSegment))
        .willReturn(okJson(singleItemJson)))

    ItemService[IO](config).get(itemId).asserting { resp =>
      resp.Item.FullyQualifiedName should not be empty
    }
  }

  it should "return an IntuitResponseError when there is a json error response" in {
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

    ItemService[IO](config).get(itemId).assertThrowsError[IntuitResponseError] { case IntuitResponseError(url, status, errors, _, requestBody) =>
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

  it should "work agian" ignore {

    val str =
      """
        |{"Item":{"Name":"Administration Fees","Active":true,"FullyQualifiedName":"Administration Fees","Taxable":false,"UnitPrice":0,"Type":"Service","IncomeAccountRef":{"value":"144","name":"4400 Other Production Services"},"PurchaseCost":0,"TrackQtyOnHand":false,"domain":"QBO","sparse":false,"Id":"320","SyncToken":"1","MetaData":{"CreateTime":"2018-02-24T15:29:17-08:00","LastUpdatedTime":"2023-01-03T17:02:35-08:00"}},"time":"2024-07-13T06:33:06.590-07:00"}
        |""".stripMargin


    import io.circe.syntax._

    Future.successful(succeed)
  }


  trait Context {
    def setup() = {
      val itemId: ItemId = ItemId("320")
      wireMockServer.stubFor(
        WireMock.get(urlEqualTo(config.itemUri.addPath(itemId.value).toString()))
          .willReturn(okJson(singleItemJson))
      )
    }
  }
}

