package com.jcube.quickbooks.services

import cats.effect.IO
import cats.implicits.catsSyntaxOptionId
import com.github.tomakehurst.wiremock.client.WireMock
import com.github.tomakehurst.wiremock.client.WireMock.{okJson, urlPathEqualTo, urlPathMatching}
import com.jcube.quickbooks.model.Config
import com.jcube.quickbooks.model.online.DetailType.Other
import com.jcube.quickbooks.model.online.Invoice.{DocNumber, InvoiceId}
import com.jcube.quickbooks.model.online.{DetailType, Invoice, InvoiceResponse}
import com.jcube.quickbooks.services.InvoiceServiceSpec.{invoiceResponseJson, j}
import io.circe.literal._
import io.circe.syntax.EncoderOps

class InvoiceServiceSpec extends AsyncUnitSpec with WireMockSupport {
  lazy val pathSegment: String = config.invoiceUrl.pathSegments.toString

  "InvoiceService" should "create an invoice" in {
    val invoiceId = InvoiceId("someInvoiceId")
    val response = invoiceResponseJson.as[InvoiceResponse].map(ir => {
      ir.copy(ir.Invoice.copy(Id = invoiceId.some))
    }).value

    wireMockServer.stubFor(
      WireMock.post(urlPathEqualTo(pathSegment))
        .willReturn(okJson(response.asJson.noSpaces)))

    val invoice = invoiceResponseJson.as[InvoiceResponse].value.Invoice

    InvoiceService[IO](config)(IO.asyncForIO, Invoice.encoder, InvoiceResponse.decoder).create(invoice).asserting { id =>
      id shouldBe invoiceId
    }
  }

  it should "parse an unknown DetailType as Other" in {
    val badDetail = "someUnknownDetailType"

    badDetail.asJson.as[DetailType] shouldBe Right(Other(badDetail))
  }

  it should "hit the real service " ignore {
    val cfg = Config.load().value

    InvoiceService[IO](cfg).get(InvoiceId("39013")).asserting {x =>
      x.Invoice.Id should not be empty
    }
  }

  it should "parse an empty query response" in {
    val response = """{"QueryResponse":{},"time":"2025-02-07T13:30:46.040-08:00"}"""

    wireMockServer.stubFor(
      WireMock.get(urlPathMatching(".*" +config.queryUrl.pathSegments.toString+ ".*"))
        .willReturn(okJson(response)))

    InvoiceService[IO](config)(IO.asyncForIO, Invoice.encoder, InvoiceResponse.decoder).getByDocNumber(DocNumber("R:123")).asserting { _ shouldBe empty}
  }
  it should "work" in {

   val x =
      json"""
            {
              "LineNum" : 1,
              "Description" : "EP - Studio A - 2 to 7 hours - with Engineer<br/>EP - Studio A with Any Engineer: 20/02/2024 14:00 > 16:00 (#322)",
              "Amount" : 180.0,
              "DetailType" : "SalesItemLineDetail",
              "SalesItemLineDetail" : {
                "ItemRef" : {
                  "value" : "506",
                  "name" : "EP - Studio A - 2 to 7 hours - with Engineer"
                },
                "UnitPrice" : 180.0,
                "Qty" : 1.0,
                "ItemAccountRef" : {
                  "value" : "Room Services Sales",
                  "name" : "139"
                },
                "TaxCodeRef" : null,
                "TaxClassificationRef" : null
              }
            }
        """

    j.as[Invoice].toOption should not be empty
  }

  it should "delete an invoice" ignore {
    val cfg = Config.load().value

    val invoiceSvc = InvoiceService[IO](cfg)

    for {
      inv <- invoiceSvc.getByDocNumber(DocNumber("3697")).map(_.get)
      _ <- invoiceSvc.delete(inv)
      maybeInv <- invoiceSvc.getByDocNumber(DocNumber("3697"))
    } yield {
      maybeInv shouldBe empty
    }
  }
}

object InvoiceServiceSpec {
  val j = json"""{"Id":null,"DocNumber":"R:1858","Line":[{"LineNum":1,"Description":null,"Amount":150.0,"DetailType":"SalesItemLineDetail","SalesItemLineDetail":{"ItemRef":{"value":"296","name":"Ctrl Rm B Hrly"},"UnitPrice":50.0,"Qty":3.0,"ItemAccountRef":{"value":"Room Services Sales","name":"139"},"DiscountAmt":null}}],"TxnTaxDetail":{"TaxLine":[]},"CustomerRef":{"value":"808","name":null},"DueDate":"2017-12-06","BillEmail":null,"TxnDate":"2017-12-06"}"""
  val invoiceResponseJson =
    json"""
{      "Invoice":{
  "DocNumber" : "INV-KREID-TEST1",
  "LinkedTxn" : [
  ],
  "Line" : [
    {
      "LineNum" : 1,
      "Description" : "EP - Studio A - 2 to 7 hours - with Engineer<br/>EP - Studio A with Any Engineer: 20/02/2024 14:00 > 16:00 (#322)",
      "Amount" : 180.0,
      "DetailType" : "SalesItemLineDetail",
      "SalesItemLineDetail" : {
        "ItemRef" : {
          "value" : "506",
          "name" : "EP - Studio A - 2 to 7 hours - with Engineer"
        },
        "UnitPrice" : 180.0,
        "Qty" : 1.0,
        "ItemAccountRef" : {
          "value" : "Room Services Sales",
          "name" : "139"
        },
        "TaxCodeRef" : null,
        "TaxClassificationRef" : null
      }
    },
    {
      "LineNum" : 2,
      "Description" : "EP - Engineers<br/>EP Engineer - Adrian Solis: 23/02/2024 22:00 > 23:00 (#371)",
      "Amount" : 15.0,
      "DetailType" : "SalesItemLineDetail",
      "SalesItemLineDetail" : {
        "ItemRef" : {
          "value" : "501",
          "name" : "EP - Engineers"
        },
        "UnitPrice" : 15.0,
        "Qty" : 1.0,
        "ItemAccountRef" : {
          "value" : "People Services Sales",
          "name" : "138"
        },
        "TaxCodeRef" : null,
        "TaxClassificationRef" : null
      }
    },
    {
      "LineNum" : 3,
      "Description" : "Studio A - 8 hours",
      "Amount" : 440.0,
      "DetailType" : "SalesItemLineDetail",
      "SalesItemLineDetail" : {
        "ItemRef" : {
          "value" : "508",
          "name" : "Stu A w/o Engineer - 8+ Hrs Credit"
        },
        "UnitPrice" : 440.0,
        "Qty" : 1.0,
        "ItemAccountRef" : {
          "value" : "Room Services Sales",
          "name" : "139"
        },
        "TaxCodeRef" : null,
        "TaxClassificationRef" : null
      }
    }
  ],
  "TxnTaxDetail" : {
    "TaxLine" : [
      {
        "TaxLineDetail" : {
          "TaxRateRef" : {
            "value" : "3"
          }
        },
        "DetailType" : "TaxLineDetail"
      },
      {
        "TaxLineDetail" : {
          "TaxRateRef" : {
            "value" : "5"
          }
        },
        "DetailType" : "TaxLineDetail"
      },
      {
        "TaxLineDetail" : {
          "TaxRateRef" : {
            "value" : "4"
          }
        },
        "DetailType" : "TaxLineDetail"
      },
      {
        "TaxLineDetail" : {
          "TaxRateRef" : {
            "value" : "2"
          }
        },
        "DetailType" : "TaxLineDetail"
      }
    ]
  },
  "CustomerRef" : {
    "value" : "1046",
    "name" : "Trevor Lambert Test"
  }
},
"time": "2024-09-12T13:34:37.495-07:00"
}
        """
}
