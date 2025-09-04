package com.jcube.quickbooks.services

import cats.effect.IO
import cats.implicits.catsSyntaxOptionId
import com.github.tomakehurst.wiremock.client.WireMock
import com.github.tomakehurst.wiremock.client.WireMock.{okJson, postRequestedFor, urlPathEqualTo}
import com.jcube.quickbooks.model.Config
import com.jcube.quickbooks.model.online.Deposit.DepositToAccountRef
import com.jcube.quickbooks.model.online.Invoice.{DocNumber, InvoiceId}
import com.jcube.quickbooks.model.online.Payment.{PaymentId, PaymentLine, PaymentQueryResponse}
import com.jcube.quickbooks.model.online.TxnType.Payment
import com.jcube.quickbooks.model.online.{CustomerRef, Invoice, LinkedTxn, PaymentResponse, TxnTaxDetail, TxnType}
import com.jcube.quickbooks.services.PaymentServiceSpec.{captureMultipleErrors, paymentResponseStr}
import io.circe.generic.auto._
import io.circe.literal.JsonStringContext
import io.circe.parser
import io.circe.syntax.EncoderOps
import org.scalatest.OptionValues.convertOptionToValuable
import sttp.model.{HeaderNames, MediaType, Uri}

import java.time.{LocalDate, ZonedDateTime}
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
    val emptyResponse = json"""{"QueryResponse":{},"time":"2025-02-10T18:46:16.123-08:00"}"""
    val paymentResponse = emptyResponse.as[PaymentQueryResponse].value

    paymentResponse.QueryResponse shouldBe empty
  }

  it should "work" ignore {
    val str = "https://qbonline.api.intuit.com/v3/company/0000000000/payment/38674"
    val uri = Uri.parse(str).value

    succeed
  }

  it should "parse this json" in {
    val jsonString = """{"QueryResponse":{"Payment":[{"CustomerRef":{"value":"1922","name":"Harborview Chapel"},"DepositToAccountRef":{"value":"67"},"PaymentMethodRef":{"value":"22"},"PaymentRefNum":"1428053860","TotalAmt":575.00,"UnappliedAmt":0,"ProcessPayment":false,"domain":"QBO","sparse":false,"Id":"33160","SyncToken":"0","MetaData":{"CreateTime":"2024-05-04T02:11:22-07:00","LastUpdatedTime":"2024-05-04T02:11:22-07:00"},"TxnDate":"2023-06-05","CurrencyRef":{"value":"USD","name":"United States Dollar"},"Line":[{"Amount":575.00,"LinkedTxn":[{"TxnId":"33159","TxnType":"Invoice"}],"LineEx":{"any":[{"name":"{http://schema.intuit.com/finance/v3}NameValue","declaredType":"com.intuit.schema.finance.v3.NameValue","scope":"javax.xml.bind.JAXBElement$GlobalScope","value":{"Name":"txnId","Value":"33159"},"nil":false,"globalScope":true,"typeSubstituted":false},{"name":"{http://schema.intuit.com/finance/v3}NameValue","declaredType":"com.intuit.schema.finance.v3.NameValue","scope":"javax.xml.bind.JAXBElement$GlobalScope","value":{"Name":"txnOpenBalance","Value":"575.00"},"nil":false,"globalScope":true,"typeSubstituted":false},{"name":"{http://schema.intuit.com/finance/v3}NameValue","declaredType":"com.intuit.schema.finance.v3.NameValue","scope":"javax.xml.bind.JAXBElement$GlobalScope","value":{"Name":"txnReferenceNumber","Value":"4053"},"nil":false,"globalScope":true,"typeSubstituted":false}]}}]},{"CustomerRef":{"value":"1922","name":"Harborview Chapel"},"DepositToAccountRef":{"value":"67"},"PaymentMethodRef":{"value":"17"},"PaymentRefNum":"Stripe","TotalAmt":575.00,"UnappliedAmt":575.00,"ProcessPayment":false,"domain":"QBO","sparse":false,"Id":"22679","SyncToken":"1","MetaData":{"CreateTime":"2023-06-05T15:42:02-07:00","LastUpdatedTime":"2024-05-03T17:49:38-07:00"},"TxnDate":"2023-06-05","CurrencyRef":{"value":"USD","name":"United States Dollar"},"LinkedTxn":[{"TxnId":"22742","TxnType":"Deposit"}],"Line":[]}],"startPosition":1,"maxResults":2},"time":"2025-02-26T19:44:33.497-08:00"}"""

    val resp = parser.parse(jsonString).value.as[PaymentQueryResponse]
    val x = resp.value.QueryResponse.value.Payment.flatMap(_.Line.flatMap(_.LinkedTxn))

    val json = """{"TxnId":"22742","TxnType":"Deposit"}"""

    val txn = parser.parse(json).value.as[LinkedTxn].value

    succeed
  }

  it should "query a Payment" ignore {
    val cfg = config.copy(queryUrl = Uri.parse("https://qbonline.api.intuit.com/v3/company/0000000000/query").value)

    PaymentService[IO](cfg).query(LocalDate.of(2018, 5, 29), CustomerRef.forId("858"))
      .map(response => response.QueryResponse.toList.flatMap(_.Payment.filter(payment => payment.UnappliedAmt.exists(_ > 0.0))))
      .asserting { resp =>
        println(resp.asJson)
        resp should not be empty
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

  it should "fetch payments by customer" in {
    val config = Config.load().value

    PaymentService[IO](config).query(LocalDate.of(2017, 1, 4), CustomerRef.forId("713")).asserting { r =>
      val payments = r.QueryResponse.toList.flatMap(_.Payment).filter(_.UnappliedAmt.exists(_ > 0))
      println(payments.flatMap(_.UnappliedAmt.toList).mkString(",\n"))
      succeed
    }
  }

  "PaymentService" should "only unlink PaymentLine with LinkedTxn matching the invoice ID" in {
    val invoiceId = "148"
    val paymentId = "38674"
    val invoice = Invoice(
      SyncToken = Some("1"),
      Id = Some(InvoiceId(invoiceId)),
      DocNumber = Invoice.DocNumber("INV-001"),
      Line = List.empty,
      TxnTaxDetail = TxnTaxDetail(Nil),
      CustomerRef = CustomerRef("1922", Some("Harborview Chapel")),
      DueDate = Some(LocalDate.now),
      BillEmail = None,
      TxnDate = Some(LocalDate.now),
      Balance = Some(575.00),
      LinkedTxn = List(
        LinkedTxn(TxnId = paymentId, TxnType = TxnType.Payment)
      )
    )

    // Payment has two lines, one linked to the invoice, one not
    val payment = com.jcube.quickbooks.model.online.Payment(
      Id = PaymentId(paymentId),
      SyncToken = Some("8"),
      Line = List(
        PaymentLine(
          Amount = 200.0,
          LinkedTxn = List(LinkedTxn(TxnId = invoiceId, TxnType = TxnType.Invoice))
        ),
        PaymentLine(
          Amount = 100.0,
          LinkedTxn = List(LinkedTxn(TxnId = "999", TxnType = TxnType.Invoice))
        )
      ),
      CustomerRef = Some(CustomerRef("1046", Some("Trevor Lambert Test"))),
      DepositToAccountRef = None,
      PaymentRefNum = Some("TEST2"),
      TotalAmt = 300.0.some,
      UnappliedAmt = Some(0),
      ProcessPayment = None,
      domain = None,
      sparse = Some(false),
      MetaData = None,
      TxnDate = Some(LocalDate.now),
      CurrencyRef = None,
      ProjectRef = None,
      PaymentMethodRef = None,
      PrivateNote = None,
      TxnSource = None,
      CreditCardPayment = None,
      TaxExemptionRef = None,
      LinkedTxn = None
    )

    val paymentResponse = PaymentResponse(payment, ZonedDateTime.now())

    // Stub GET for payment
    wireMockServer.stubFor(
      WireMock.get(urlPathEqualTo(s"/payment/$paymentId"))
        .willReturn(okJson(paymentResponse.asJson.noSpaces)
          .withHeader(HeaderNames.ContentType, MediaType.ApplicationJson.toString()))
    )

    // Stub POST for payment update
    wireMockServer.stubFor(
      WireMock.post(urlPathEqualTo("/payment"))
        .willReturn(okJson("{}")
          .withHeader(HeaderNames.ContentType, MediaType.ApplicationJson.toString()))
    )

    val paymentService = PaymentService[IO](config)

    paymentService.unlinkPaymentsFromInvoices(List(invoice)).unsafeToFuture().map { _ =>
      // Verify that the update POST only contains the PaymentLine not linked to the invoice
      val expectedUpdatedPayment = payment.copy(
        Line = payment.Line.filterNot(_.LinkedTxn.exists(txn => txn.TxnType == TxnType.Invoice && txn.TxnId == invoiceId))
      )
      wireMockServer.verify(
        postRequestedFor(urlPathEqualTo("/payment"))
          .withRequestBody(WireMock.equalToJson(expectedUpdatedPayment.asJson.noSpaces))
      )
      succeed
    }
  }

  it should "fetch payments by a list of IDS" ignore {
    val config = Config.load().value

    val paymentIds = List("18156", "35045").map(PaymentId.apply)

    val paymentService = PaymentService[IO](config)

    paymentService.get(paymentIds).asserting {
      _ should not be empty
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
