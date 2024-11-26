package com.jcube.quickbooks.services

import cats.effect.IO
import com.github.tomakehurst.wiremock.client.WireMock
import com.github.tomakehurst.wiremock.client.WireMock.{equalTo, okJson, urlPathEqualTo}
import com.jcube.quickbooks.model.{Config, TaxRateId}
import com.jcube.quickbooks.services.TaxRateServiceSpec.jsonResponse
import io.circe.literal.JsonStringContext

class TaxRateServiceSpec extends AsyncUnitSpec with WireMockSupport {

  "TaxRateService" should "fetch TaxRates given Ids" in {
    val ids = List("2", "3").map(TaxRateId.apply)

    wireMockServer.stubFor(
      WireMock.get(urlPathEqualTo("/query"))
        .withQueryParam("query", equalTo(s"select * from TaxRate where Id in ('2','3')"))
        .willReturn(okJson(jsonResponse.noSpaces)))

    TaxRateService[IO](config).get(ids: _*).asserting { result =>
      result.size shouldBe 2
    }
  }

  it should "get a real taxRate" ignore {
    val cfg = Config.load().value

    val service = TaxRateService[IO](cfg)

    {
      for {
        r1 <- service.get(List("2", "3", "4").map(TaxRateId.apply): _*)
        r2 <- service.get(List("2", "3", "4").map(TaxRateId.apply): _*)
      } yield r1
    }.asserting {
      _.size shouldBe 3
    }
  }
}

object TaxRateServiceSpec {
  val jsonResponse =
    json"""
{
  "QueryResponse": {
    "TaxRate": [
      {
        "Name": "Texas State",
        "Description": "Texas State",
        "Active": true,
        "RateValue": 6.25,
        "AgencyRef": {
          "value": "1"
        },
        "TaxReturnLineRef": {
          "value": "1"
        },
        "SpecialTaxType": "NONE",
        "DisplayType": "ReadOnly",
        "domain": "QBO",
        "sparse": false,
        "Id": "2",
        "SyncToken": "0",
        "MetaData": {
          "CreateTime": "2020-01-20T11:54:15-08:00",
          "LastUpdatedTime": "2020-01-20T11:54:15-08:00"
        }
      },
      {
        "Name": "Texas, El Paso County",
        "Description": "Texas, El Paso County",
        "Active": true,
        "RateValue": 0.5,
        "AgencyRef": {
          "value": "1"
        },
        "TaxReturnLineRef": {
          "value": "1"
        },
        "SpecialTaxType": "NONE",
        "DisplayType": "ReadOnly",
        "domain": "QBO",
        "sparse": false,
        "Id": "3",
        "SyncToken": "0",
        "MetaData": {
          "CreateTime": "2020-01-20T11:54:15-08:00",
          "LastUpdatedTime": "2020-01-20T11:54:15-08:00"
        }
      }
    ],
    "startPosition": 1,
    "maxResults": 2,
    "totalCount": 2
  },
  "time": "2024-10-10T15:05:29.702-07:00"
}
        """
}
