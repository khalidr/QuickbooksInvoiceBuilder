package com.jcube.quickbooks.services

import cats.effect.IO
import com.github.tomakehurst.wiremock.client.WireMock
import com.github.tomakehurst.wiremock.client.WireMock.{equalTo, okJson, urlPathEqualTo}
import com.jcube.quickbooks.model.TaxCodeId
import com.jcube.quickbooks.services.TaxCodeServiceSpec.taxCodeResponse
import io.circe.literal.JsonStringContext

class TaxCodeServiceSpec extends AsyncUnitSpec with WireMockSupport {

  "TaxCodeService" should "fetch a TaxCode" in {
    val taxCodeService = TaxCodeService[IO](config)
    val taxCodeId = TaxCodeId("3")
    wireMockServer.stubFor(
    WireMock.get(urlPathEqualTo("/query"))
      .withQueryParam("query", equalTo(s"select * from TaxCode where Id = '${taxCodeId.value}'"))
      .willReturn(okJson(taxCodeResponse.noSpaces)))

    taxCodeService.get(taxCodeId).asserting {
      _ should not be empty
    }
  }
}

object TaxCodeServiceSpec {
  val taxCodeResponse =
    json"""
          {
  "QueryResponse": {
    "TaxCode": [
      {
        "Name": "TX-El Paso-El Paso-3071889",
        "Description": "TX-El Paso-El Paso-3071889",
        "Active": true,
        "Taxable": true,
        "TaxGroup": true,
        "SalesTaxRateList": {
          "TaxRateDetail": [
            {
              "TaxRateRef": {
                "value": "2",
                "name": "Texas State"
              },
              "TaxTypeApplicable": "TaxOnAmount",
              "TaxOrder": 0
            },
            {
              "TaxRateRef": {
                "value": "3",
                "name": "Texas, El Paso County"
              },
              "TaxTypeApplicable": "TaxOnAmount",
              "TaxOrder": 0
            },
            {
              "TaxRateRef": {
                "value": "4",
                "name": "Texas, El Paso City"
              },
              "TaxTypeApplicable": "TaxOnAmount",
              "TaxOrder": 0
            },
            {
              "TaxRateRef": {
                "value": "5",
                "name": "Texas, El Paso Ctd District"
              },
              "TaxTypeApplicable": "TaxOnAmount",
              "TaxOrder": 0
            }
          ]
        },
        "PurchaseTaxRateList": {
          "TaxRateDetail": []
        },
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
    "maxResults": 1,
    "totalCount": 1
  },
  "time": "2024-10-09T18:15:34.394-07:00"
}
        """
}
