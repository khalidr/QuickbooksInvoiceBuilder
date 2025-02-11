package com.jcube.quickbooks.services

import cats.effect.IO
import com.github.tomakehurst.wiremock.client.WireMock
import com.github.tomakehurst.wiremock.client.WireMock.{okJson, urlPathEqualTo}
import com.jcube.quickbooks.model.online.Invoice.InvoiceId
import com.jcube.quickbooks.model.online.Payment.PaymentId
import com.jcube.quickbooks.model.online.PaymentQueryKey.UnappliedAmount
import com.jcube.quickbooks.model.online.{CustomerRef, PaymentQueryKey, PaymentQueryResponse}
import com.jcube.quickbooks.services.PaymentServiceSpec.{captureMultipleErrors, paymentResponseStr}
import io.circe.generic.auto._
import io.circe.syntax.EncoderOps
import org.scalatest.OptionValues.convertOptionToValuable
import sttp.model.{HeaderNames, MediaType, Uri}

import java.time.LocalDate
import scala.language.postfixOps

class PaymentServiceSpec extends AsyncUnitSpec with WireMockSupport {

  lazy private val paymentUrl: Uri = config.paymentUrl
  lazy private val pathSegment = paymentUrl.pathSegments.toString

  "PaymentService" should "associate payments with invoices" in {
        val getPathSegment = paymentUrl.addPath("38674").pathSegments.toString

        wireMockServer.stubFor(
          WireMock.get(urlPathEqualTo(getPathSegment))
            .willReturn(okJson(paymentResponseStr)
              .withHeader(HeaderNames.ContentType, MediaType.ApplicationJson.toString())))

        wireMockServer.stubFor(
          WireMock.post(urlPathEqualTo(pathSegment))
            .willReturn(
              okJson("{}")
                .withHeader(HeaderNames.ContentType, MediaType.ApplicationJson.toString())))

    val paymentService = PaymentService[IO](config)

    val paymentId = PaymentId("38674")
    val updateResult = for {
      paymentResp <- paymentService.get(paymentId)
      linkedPayment <- paymentResp.Payment.withLinkedInvoice[IO](InvoiceId("148"))
      updated <- paymentService.update(linkedPayment)
    } yield updated

    updateResult *> paymentService.get(paymentId) asserting { paymentResponse =>
      paymentResponse.Payment.Line should not be empty
    }
  }

  it should "parse an empty response " in {
    val emptyResponse = """{"QueryResponse":{},"time":"2025-02-10T18:46:16.123-08:00"}"""
    val paymentResponse = emptyResponse.asJson.as[PaymentQueryResponse].value

    paymentResponse.QueryResponse shouldBe empty
  }

  it should "work" ignore {
    val str = "https://qbonline.api.intuit.com/v3/company/0000000000/payment/38674"
    val uri = Uri.parse(str).value

    succeed
  }

  it should "query a Payment" ignore {
    val cfg = config.copy(baseUrl = Uri.parse("https://qbonline.api.intuit.com/v3/company/0000000000").value)

    PaymentService[IO](cfg).query(PaymentQueryKey(UnappliedAmount(90), LocalDate.parse("2021-05-10"), CustomerRef.forId("1183")))
      .asserting { resp =>
        resp.QueryResponse.value.Payment should not be empty
      }
  }

  it should "capture multiple errors" ignore {
    val action1: IO[Int] = IO.raiseError(new RuntimeException("Error 1"))
    val action2: IO[Int] = IO.pure(2)
    val action3: IO[Int] = IO.raiseError(new RuntimeException("Error 3"))

    val actions = List(action1, action2, action3)

    val result: IO[List[Int]] = captureMultipleErrors(actions)

    result.attempt.flatMap {
      case Left(errors) => IO(println(s"Errors: ${errors.getMessage}"))
      case Right(values) => IO(println(s"Values: $values"))
    }.asserting { _ =>
      succeed
    }
  }
}


object PaymentServiceSpec {
  val paymentResponseStr: String =
    /*"""
      |{
      |  "Payment" : {
      |    "CustomerRef" : {
      |      "value" : "1",
      |      "name" : "Amy's Bird Sanctuary"
      |    },
      |    "DepositToAccountRef" : {
      |      "value" : "4"
      |    },
      |    "TotalAmt" : 25.00,
      |    "UnappliedAmt" : 0,
      |    "ProcessPayment" : false,
      |    "domain" : "QBO",
      |    "sparse" : false,
      |    "Id" : "147",
      |    "SyncToken" : "3",
      |    "MetaData" : {
      |      "CreateTime" : "2024-08-20T11:32:38-07:00",
      |      "LastUpdatedTime" : "2024-08-20T17:19:01-07:00"
      |    },
      |    "TxnDate" : "2024-08-20",
      |    "CurrencyRef" : {
      |      "value" : "USD",
      |      "name" : "United States Dollar"
      |    },
      |    "Line" : [
      |      {
      |        "Amount" : 25.00,
      |        "LinkedTxn" : [
      |          {
      |            "TxnId" : "148",
      |            "TxnType" : "Invoice"
      |          }
      |        ],
      |        "LineEx" : {
      |          "any" : [
      |            {
      |              "name" : "{http://schema.intuit.com/finance/v3}NameValue",
      |              "declaredType" : "com.intuit.schema.finance.v3.NameValue",
      |              "scope" : "javax.xml.bind.JAXBElement$GlobalScope",
      |              "value" : {
      |                "Name" : "txnId",
      |                "Value" : "148"
      |              },
      |              "nil" : false,
      |              "globalScope" : true,
      |              "typeSubstituted" : false
      |            },
      |            {
      |              "name" : "{http://schema.intuit.com/finance/v3}NameValue",
      |              "declaredType" : "com.intuit.schema.finance.v3.NameValue",
      |              "scope" : "javax.xml.bind.JAXBElement$GlobalScope",
      |              "value" : {
      |                "Name" : "txnOpenBalance",
      |                "Value" : "25.00"
      |              },
      |              "nil" : false,
      |              "globalScope" : true,
      |              "typeSubstituted" : false
      |            },
      |            {
      |              "name" : "{http://schema.intuit.com/finance/v3}NameValue",
      |              "declaredType" : "com.intuit.schema.finance.v3.NameValue",
      |              "scope" : "javax.xml.bind.JAXBElement$GlobalScope",
      |              "value" : {
      |                "Name" : "txnReferenceNumber",
      |                "Value" : "1040"
      |              },
      |              "nil" : false,
      |              "globalScope" : true,
      |              "typeSubstituted" : false
      |            }
      |          ]
      |        }
      |      }
      |    ]
      |  },
      |  "time" : "2024-08-20T17:19:01.853-07:00"
      |}
      |""".stripMargin*/ {
    """
      |{
      |    "Payment": {
      |        "CustomerRef": {
      |            "value": "1046",
      |            "name": "Trevor Lambert Test"
      |        },
      |        "DepositToAccountRef": {
      |            "value": "67"
      |        },
      |        "PaymentRefNum": "TEST2",
      |        "TotalAmt": 200.00,
      |        "UnappliedAmt": 0,
      |        "ProcessPayment": false,
      |        "domain": "QBO",
      |        "sparse": false,
      |        "Id": "38674",
      |        "SyncToken": "8",
      |        "MetaData": {
      |            "CreateTime": "2024-06-24T19:07:32-07:00",
      |            "LastUpdatedTime": "2024-07-24T19:10:08-07:00"
      |        },
      |        "TxnDate": "2024-04-06",
      |        "CurrencyRef": {
      |            "value": "USD",
      |            "name": "United States Dollar"
      |        },
      |        "Line": [
      |            {
      |                "Amount": 200.00,
      |                "LinkedTxn": [
      |                    {
      |                        "TxnId": "38781",
      |                        "TxnType": "Invoice"
      |                    }
      |                ],
      |                "LineEx": {
      |                    "any": [
      |                        {
      |                            "name": "{http://schema.intuit.com/finance/v3}NameValue",
      |                            "declaredType": "com.intuit.schema.finance.v3.NameValue",
      |                            "scope": "javax.xml.bind.JAXBElement$GlobalScope",
      |                            "value": {
      |                                "Name": "txnId",
      |                                "Value": "38781"
      |                            },
      |                            "nil": false,
      |                            "globalScope": true,
      |                            "typeSubstituted": false
      |                        },
      |                        {
      |                            "name": "{http://schema.intuit.com/finance/v3}NameValue",
      |                            "declaredType": "com.intuit.schema.finance.v3.NameValue",
      |                            "scope": "javax.xml.bind.JAXBElement$GlobalScope",
      |                            "value": {
      |                                "Name": "txnOpenBalance",
      |                                "Value": "635.00"
      |                            },
      |                            "nil": false,
      |                            "globalScope": true,
      |                            "typeSubstituted": false
      |                        },
      |                        {
      |                            "name": "{http://schema.intuit.com/finance/v3}NameValue",
      |                            "declaredType": "com.intuit.schema.finance.v3.NameValue",
      |                            "scope": "javax.xml.bind.JAXBElement$GlobalScope",
      |                            "value": {
      |                                "Name": "txnReferenceNumber",
      |                                "Value": "INV-0066_KREID_TEST"
      |                            },
      |                            "nil": false,
      |                            "globalScope": true,
      |                            "typeSubstituted": false
      |                        }
      |                    ]
      |                }
      |            }
      |        ]
      |    },
      |    "time": "2024-07-25T14:40:23.707-07:00"
      |}
      |""".stripMargin
  }

  case class MultipleErrors(errors: List[Throwable]) extends Throwable {
    override def getMessage: String = errors.map(_.getMessage).mkString(", ")
  }

  import cats.effect.Sync
  import cats.syntax.all._

  def captureMultipleErrors[F[_] : Sync, A](actions: List[F[A]]): F[List[A]] = {
    actions.traverse(_.attempt).flatMap { results =>
      val (errors, successes) = results.partitionMap(identity)
      if (errors.isEmpty) {
        successes.pure[F]
      } else {
        Sync[F].raiseError(MultipleErrors(errors))
      }
    }
  }
}
