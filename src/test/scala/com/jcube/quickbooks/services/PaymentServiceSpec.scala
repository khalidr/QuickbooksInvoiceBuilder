package com.jcube.quickbooks.services

import cats.effect.IO
import com.github.tomakehurst.wiremock.client.WireMock
import com.github.tomakehurst.wiremock.client.WireMock.{okJson, urlPathEqualTo}
import com.jcube.quickbooks.model.online.Invoice.InvoiceId
import com.jcube.quickbooks.model.online.Payment.PaymentId
import com.jcube.quickbooks.model.online.{LinkedTxn, PaymentLine, SlimPayment}
import com.jcube.quickbooks.services.PaymentServiceSpec.{captureMultipleErrors, paymentResponseStr}
import io.circe.generic.auto._
import sttp.model.{HeaderNames, MediaType, Uri}

class PaymentServiceSpec extends AsyncUnitSpec with WireMockSupport {

  lazy private val paymentUrl: Uri = config.paymentUrl
  lazy private val pathSegment = paymentUrl.pathSegments.toString

  "PaymentService" should "associate payments with invoices" ignore {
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

    PaymentService[IO](config)
      .update(SlimPayment(PaymentId("38674"), PaymentLine(200, List(LinkedTxn(InvoiceId("38781"), "Invoice")))) :: Nil)
      .asserting(_ => succeed)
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
  val paymentResponseStr: String = {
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
