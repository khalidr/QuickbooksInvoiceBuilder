package com.jcube.quickbooks.services

import cats.effect.IO
import com.github.tomakehurst.wiremock.client.WireMock
import com.github.tomakehurst.wiremock.client.WireMock.{aResponse, any, anyRequestedFor, anyUrl, create, equalTo, okJson, urlPathEqualTo}
import com.jcube.quickbooks.model.audit.AuditRequest.EventType.DELETE
import com.jcube.quickbooks.model.audit.What.AuditId
import com.jcube.quickbooks.model.audit.{AuditRecord, AuditRecords}
import com.jcube.quickbooks.model.online.Payment.{NameValuePair, PaymentId}
import com.jcube.quickbooks.model.online.{CustomerRef, Invoice, InvoiceResponse, InvoiceWithAuditId, MetaData, Payment}
import com.jcube.quickbooks.services.UnappliedPaymentsProvider.PotentialPayment
import com.jcube.quickbooks.services.UnappliedPaymentsProviderSpec.{auditRecordR1870, auditRecordR1961, auditRecords, auditRecordsWithBalanceIncrease, auditRecordsWithDiscounts, invoice39542, invoice39608}
import io.circe.generic.auto._
import io.circe.literal.JsonStringContext
import io.circe.parser
import io.circe.syntax.EncoderOps
import org.scalatest.EitherValues
import sttp.model.{HeaderNames, MediaType, StatusCode, Uri}

import java.time.{LocalDateTime, ZonedDateTime}
import scala.io.Source
import scala.util.Using

class UnappliedPaymentsProviderSpec extends AsyncUnitSpec with WireMockSupport {

  "UnappliedPaymentProvider" should "fetch unapplied payments for a customers invoice audit record" ignore {
    val cfg = config.copy(baseUrl = Uri.parse("https://qbonline.api.intuit.com/v3/company/0000000000").value)

    val paymentService = PaymentService[IO](cfg)

    val auditRecordsJson = Using.resource(Source.fromFile("auditRecords_14828.json")) { s =>
      s.getLines().mkString("\n")
    }

    val auditRecords = parser.parse(auditRecordsJson).value.as[AuditRecords].value.logs

    /*UnappliedPaymentsProvider(paymentService).apply(auditRecords).asserting { result =>
      result should not be empty
    }*/

    succeed
  }

  "findUnappliedPaymentsByAuditRecord" should "not use the same payment for multiple invoices" in {
    val paymentService = PaymentService[IO](config)

    wireMockServer.stubFor(
      WireMock.get(urlPathEqualTo("/query"))
        .withQueryParam("query", equalTo("select * from Payment Where CustomerRef='845' and TxnDate >= '2018-01-01' Order By TxnDate"))
        .willReturn(okJson(Resources.Customer845.customer845UnappliedPaymentJson))
    )

    val paymentsMap = List(auditRecordR1961, auditRecordR1870).flatMap(_.logs)
      .distinct // there are indeed duplicates
      .filterNot(_.what.eventType.contains(DELETE))
      .groupBy(_.what.id)
      .view.mapValues(_.sortBy(record => record.when.createdDate.toInstant))
      .toMap

    val invoices = {
      List(
        InvoiceWithAuditId(
          invoice = Some(invoice39542), auditId = AuditId("8140")
        ),
        InvoiceWithAuditId(
          invoice = Some(invoice39608), auditId = AuditId("8408")
        )
      )
    }

    val payments = UnappliedPaymentsProvider[IO](paymentService,paymentsMap).findUnappliedPaymentsByAuditRecord(invoices)

    payments.asserting { result =>
      WireMock.verify(
        WireMock.getRequestedFor(urlPathEqualTo("/query"))
          .withQueryParam("query", WireMock.equalTo("select * from Payment Where CustomerRef='845' and TxnDate >= '2018-01-01' Order By TxnDate"))
      )

      WireMock.verify(0,
        WireMock.getRequestedFor(urlPathEqualTo("/query"))
          .withQueryParam("query", WireMock.equalTo("select * from Payment Where CustomerRef='845' and TxnDate >= '2018-05-01' Order By TxnDate"))
      )

      val list1= result.head.payments
      val list2 = result.last.payments

      val sharedPayments = list1 intersect list2
      sharedPayments.size shouldBe 0
    }
  }

  it should "detect payments using audit records that have discounts" in {
    val potentialPayments = UnappliedPaymentsProvider.detectPaymentsFromAuditBalanceReductions(sortByCreatedDate(auditRecordsWithDiscounts.logs))

    potentialPayments.map(_.amount) should contain theSameElementsAs List(300.00, 150.00)
  }

  it should "detect payments" in {
    val potentialPayments = UnappliedPaymentsProvider.detectPaymentsFromAuditBalanceReductions(sortByCreatedDate(auditRecords.logs))

    potentialPayments should not be empty
  }

  it should "detect payments when the balance increases" in {
    val potentialPayments = UnappliedPaymentsProvider.detectPaymentsFromAuditBalanceReductions(sortByCreatedDate(auditRecordsWithBalanceIncrease.logs))
    val expectedPayments = List(
      PotentialPayment(AuditId("7577"), 800.00, LocalDateTime.parse("2018-02-13T18:43:23")),
      PotentialPayment(AuditId("7577"), 850.00, LocalDateTime.parse("2018-02-13T18:44:15")),
      PotentialPayment(AuditId("7577"), 780.00, LocalDateTime.parse("2018-02-13T18:45:06")),
    )
    potentialPayments should contain theSameElementsAs  expectedPayments
  }

  "matchAuditPaymentsWithUnapplied" should "not match unapplied payments multiple times" in {
    val unappliedPayments = List(
      createPayment(PaymentId("26150"), 250.0, ZonedDateTime.parse("2024-04-01T09:25:38-07:00")),
      createPayment(PaymentId("26149"), 125.0, ZonedDateTime.parse("2024-04-01T09:25:38-07:00")),
      createPayment(PaymentId("26148"), 125.0, ZonedDateTime.parse("2024-04-01T09:24:19-07:00")),
      createPayment(PaymentId("26147"), 125.0, ZonedDateTime.parse("2024-04-01T09:22:35-07:00")),
      createPayment(PaymentId("26151"), 125.0, ZonedDateTime.parse("2024-04-05T10:16:31-07:00")),
    )
    val potentialPaymentsFromAuditRecord = PotentialPayment(AuditId("25919"), 125.0, LocalDateTime.parse("2024-04-01T09:25:38"))

    val matchingUnappliedPayments = UnappliedPaymentsProvider.matchAuditPaymentsWithUnapplied(List(potentialPaymentsFromAuditRecord), unappliedPayments)

    matchingUnappliedPayments shouldBe unappliedPayments.filter(_.Id.value == "26149")
  }

  private def createPayment(id: PaymentId, unappliedAmount: Double, createDateTime: ZonedDateTime) = {
    Payment(
      ProjectRef = None,
      CustomerRef = None,
      DepositToAccountRef = None,
      PaymentMethodRef = None,
      PaymentRefNum = None,
      PrivateNote = None,
      TotalAmt = Some(unappliedAmount),
      UnappliedAmt = Some(unappliedAmount),
      ProcessPayment = None,
      domain = None,
      sparse = None,
      Id = id,
      SyncToken = None,
      MetaData = Some(MetaData(
        CreateTime = createDateTime,
        LastModifiedByRef = None,
        LastUpdatedTime = createDateTime
      )),
      TxnDate = None,
      CurrencyRef = None,
      Line = List(),
      LinkedTxn = None,
      TxnSource = None,
      CreditCardPayment = None,
      TaxExemptionRef = None
    )
  }

  def sortByCreatedDate(records: List[AuditRecord]): List[AuditRecord] = {
    records.sortBy(record => record.when.createdDate.toInstant)
  }
}

object UnappliedPaymentsProviderSpec extends EitherValues {
  val auditRecordsWithDiscounts: AuditRecords = json"""{
                            "logs": [
                              {
                                "what": {
                                  "defaultEventDescription": "",
                                  "entity": {
                                    "TX_TYPE_ID": "4",
                                    "LIST_TYPE_ID": "7",
                                    "ELEMENTID": "7461",
                                    "TRANSACTION": {
                                      "date": "2017-06-19",
                                      "homeAmount": 150.0,
                                      "metadata": {
                                        "createdByUserId": "1388896660",
                                        "created": "2018-02-14T00:57:27Z",
                                        "modifiedByAppId": "System",
                                        "modified": "2018-02-23T00:02:53Z",
                                        "createdByAppId": "System",
                                        "modifiedByUserId": "1388896660"
                                      },
                                      "addresses": [],
                                      "customFields": [],
                                      "tagIds": [],
                                      "shippingInfo": {},
                                      "dueDate": "2017-06-19",
                                      "externalTransactionReferences": [],
                                      "type": "INVOICE",
                                      "isModifiedInClosedPeriod": false,
                                      "balance": 0.0,
                                      "referenceNumber": "1755",
                                      "purchaseOrderInfo": {},
                                      "journalEntryInfo": {
                                        "isAdjusting": false
                                      },
                                      "currency": {
                                        "currencyType": "USD",
                                        "exchangeRate": {
                                          "type": "ABSOLUTE",
                                          "value": 1.0
                                        }
                                      },
                                      "estimateInfo": {},
                                      "voided": false,
                                      "id": "7461",
                                      "sourceEntityVersion": 4,
                                      "lines": [
                                        {
                                          "homeAmount": 150.0,
                                          "deferred": false,
                                          "amount": 150.0,
                                          "netAmount": 0.0,
                                          "isModifiedInClosedPeriod": false,
                                          "accountReceivablePaidState": "HAS_BEEN",
                                          "sequence": 0,
                                          "accountId": "82",
                                          "lineOrder": 0,
                                          "referenceNumber": "1755",
                                          "userEnteredAmount": 150.0,
                                          "userEnteredHomeAmount": 150.0,
                                          "customerId": "773",
                                          "isInventoryCostingLine": false,
                                          "currency": {
                                            "currencyType": "USD",
                                            "exchangeRate": {
                                              "type": "ABSOLUTE",
                                              "value": 1.0
                                            }
                                          },
                                          "taxAmount": 0.0,
                                          "isForexGainLossLine": false,
                                          "openBalance": 0.0
                                        },
                                        {
                                          "homeAmount": -300.0,
                                          "deferred": false,
                                          "amount": -300.0,
                                          "quantity": 1.0,
                                          "productId": "65",
                                          "netAmount": 0.0,
                                          "type": "PRODUCT",
                                          "isModifiedInClosedPeriod": false,
                                          "sequence": 1,
                                          "accountId": "138",
                                          "lineOrder": 1,
                                          "rate": {
                                            "type": "ABSOLUTE",
                                            "value": 300.0
                                          },
                                          "otherAccountId": "82",
                                          "userEnteredAmount": 300.0,
                                          "userEnteredHomeAmount": 300.0,
                                          "customerId": "773",
                                          "isInventoryCostingLine": false,
                                          "currency": {
                                            "currencyType": "USD",
                                            "exchangeRate": {
                                              "type": "ABSOLUTE",
                                              "value": 1.0
                                            }
                                          },
                                          "taxAmount": 0.0,
                                          "isForexGainLossLine": false,
                                          "openBalance": 0.0
                                        },
                                        {
                                          "homeAmount": 150.0,
                                          "deferred": false,
                                          "amount": 150.0,
                                          "netAmount": 0.0,
                                          "description": "Discount",
                                          "isModifiedInClosedPeriod": false,
                                          "detailType": "DISCOUNT",
                                          "sequence": 2,
                                          "accountId": "57",
                                          "lineOrder": 2,
                                          "otherAccountId": "82",
                                          "userEnteredAmount": 150.0,
                                          "userEnteredHomeAmount": 150.0,
                                          "customerId": "773",
                                          "isInventoryCostingLine": false,
                                          "currency": {
                                            "currencyType": "USD",
                                            "exchangeRate": {
                                              "type": "ABSOLUTE",
                                              "value": 1.0
                                            }
                                          },
                                          "taxAmount": 0.0,
                                          "isForexGainLossLine": false,
                                          "openBalance": 0.0
                                        }
                                      ],
                                      "merchantAccountServiceInfo": {
                                        "amount": 0.0
                                      },
                                      "amount": 150.0,
                                      "deliveryInfo": {
                                        "deliveryType": "PRINT"
                                      },
                                      "contactId": "773",
                                      "active": true,
                                      "nonPostingTransactionInfo": {},
                                      "version": 4,
                                      "accountReceivablePaidState": "HAS_BEEN",
                                      "accountId": "82",
                                      "companyId": "0000000000",
                                      "salesPrintState": "NEEDS_TO_BE",
                                      "customFieldValues": []
                                    },
                                    "AUDIT_DATE_TIME": "2018-02-22 16:02:53",
                                    "AUDIT_ID": "0000000000-7461-0-0-1519344173",
                                    "op_ts": "2018-02-22 16:02:53.000000",
                                    "LAST_MODIFIED_UTC": "2018-02-23 00:02:53.000000000",
                                    "COMPANY_ID": "0000000000"
                                  },
                                  "entityType": "audit_info_system",
                                  "extractedFields": {},
                                  "groupEventType": "",
                                  "id": "7461",
                                  "version": "",
                                  "realmId": "0000000000",
                                  "intuitTid": "",
                                  "isGroup": false,
                                  "idempotenceKey": "audittxn_historic_0000000000_7461_0_1705014412580",
                                  "documentIsComplete": "true"
                                },
                                "when": {
                                  "createdDate": "2018-02-23T00:02:53.000Z",
                                  "updatedDate": "2018-02-23T00:02:53.000Z"
                                },
                                "where": {
                                  "deviceId": "",
                                  "ipAddress": "",
                                  "userAgent": ""
                                },
                                "who": {
                                  "accountant": "{}"
                                }
                              },
                              {
                                "what": {
                                  "defaultEventDescription": "",
                                  "entity": {
                                    "AGENT_ID": "1332518575",
                                    "TX_TYPE_ID": "4",
                                    "LIST_TYPE_ID": "7",
                                    "USER_ID": "1388896660",
                                    "TX_AMOUNT": "150.0000000",
                                    "TRANSACTION": {
                                      "date": "2017-06-19",
                                      "homeAmount": 150.0,
                                      "metadata": {
                                        "auditId": "2500000002635133789",
                                        "createdByUserId": "1388896660",
                                        "auditDateTime": "2018-02-22T16:02:42",
                                        "created": "2018-02-14T00:57:27Z",
                                        "modifiedByAppId": "System",
                                        "modified": "2018-02-23T00:02:42Z",
                                        "createdByAppId": "System",
                                        "modifiedByUserId": "1388896660"
                                      },
                                      "addresses": [],
                                      "customFields": [],
                                      "tagIds": [],
                                      "shippingInfo": {},
                                      "dueDate": "2017-06-19",
                                      "externalTransactionReferences": [],
                                      "type": "INVOICE",
                                      "isModifiedInClosedPeriod": false,
                                      "balance": 150.0,
                                      "referenceNumber": "1755",
                                      "purchaseOrderInfo": {},
                                      "journalEntryInfo": {
                                        "isAdjusting": false
                                      },
                                      "currency": {
                                        "currencyType": "USD",
                                        "exchangeRate": {
                                          "type": "ABSOLUTE",
                                          "value": 1.0
                                        }
                                      },
                                      "estimateInfo": {},
                                      "voided": false,
                                      "id": "7461",
                                      "sourceEntityVersion": 4,
                                      "lines": [
                                        {
                                          "homeAmount": 150.0,
                                          "deferred": false,
                                          "amount": 150.0,
                                          "netAmount": 0.0,
                                          "isModifiedInClosedPeriod": false,
                                          "accountReceivablePaidState": "NEEDS_TO_BE",
                                          "sequence": 0,
                                          "accountId": "82",
                                          "lineOrder": 0,
                                          "referenceNumber": "1755",
                                          "userEnteredAmount": 150.0,
                                          "userEnteredHomeAmount": 150.0,
                                          "customerId": "773",
                                          "isInventoryCostingLine": false,
                                          "currency": {
                                            "currencyType": "USD",
                                            "exchangeRate": {
                                              "type": "ABSOLUTE",
                                              "value": 1.0
                                            }
                                          },
                                          "taxAmount": 0.0,
                                          "isForexGainLossLine": false,
                                          "openBalance": 150.0
                                        },
                                        {
                                          "homeAmount": -300.0,
                                          "deferred": false,
                                          "amount": -300.0,
                                          "quantity": 1.0,
                                          "productId": "65",
                                          "netAmount": 0.0,
                                          "type": "PRODUCT",
                                          "isModifiedInClosedPeriod": false,
                                          "sequence": 1,
                                          "accountId": "138",
                                          "lineOrder": 1,
                                          "rate": {
                                            "type": "ABSOLUTE",
                                            "value": 300.0
                                          },
                                          "otherAccountId": "82",
                                          "userEnteredAmount": 300.0,
                                          "userEnteredHomeAmount": 300.0,
                                          "customerId": "773",
                                          "isInventoryCostingLine": false,
                                          "currency": {
                                            "currencyType": "USD",
                                            "exchangeRate": {
                                              "type": "ABSOLUTE",
                                              "value": 1.0
                                            }
                                          },
                                          "taxAmount": 0.0,
                                          "isForexGainLossLine": false,
                                          "openBalance": 0.0
                                        },
                                        {
                                          "homeAmount": 150.0,
                                          "deferred": false,
                                          "amount": 150.0,
                                          "netAmount": 0.0,
                                          "description": "Discount",
                                          "isModifiedInClosedPeriod": false,
                                          "detailType": "DISCOUNT",
                                          "sequence": 2,
                                          "accountId": "57",
                                          "lineOrder": 2,
                                          "otherAccountId": "82",
                                          "userEnteredAmount": 150.0,
                                          "userEnteredHomeAmount": 150.0,
                                          "customerId": "773",
                                          "isInventoryCostingLine": false,
                                          "currency": {
                                            "currencyType": "USD",
                                            "exchangeRate": {
                                              "type": "ABSOLUTE",
                                              "value": 1.0
                                            }
                                          },
                                          "taxAmount": 0.0,
                                          "isForexGainLossLine": false,
                                          "openBalance": 0.0
                                        }
                                      ],
                                      "merchantAccountServiceInfo": {
                                        "amount": 0.0
                                      },
                                      "amount": 150.0,
                                      "deliveryInfo": {
                                        "deliveryType": "PRINT"
                                      },
                                      "contactId": "773",
                                      "active": true,
                                      "nonPostingTransactionInfo": {},
                                      "version": 3,
                                      "accountReceivablePaidState": "NEEDS_TO_BE",
                                      "accountId": "82",
                                      "companyId": "0000000000",
                                      "salesPrintState": "NEEDS_TO_BE",
                                      "customFieldValues": []
                                    },
                                    "ADDITIONAL_INFO": "{\"accountantName\":\"dana@cedarlanestudios. null\",\"firmName\":\"Cedar Lane Recording Studios LLC\",\"firmId\":\"0000000001\"}",
                                    "AUDIT_ID": "2500000002635133789",
                                    "DOC_NUM": "1755",
                                    "op_ts": "2018-02-22 16:02:42.000000",
                                    "TX_NAME": "Daniel Forrest Cust",
                                    "ACTION_TYPE_ID": "4",
                                    "ELEMENTID": "7461",
                                    "TX_CURRENCY_TYPE": "1",
                                    "TX_DATE": "2017-06-19 00:00:00",
                                    "AUDIT_DATE_TIME": "2018-02-22 16:02:42",
                                    "TX_ACCOUNT": "1100 Accounts Receivable",
                                    "COMPANY_ID": "0000000000"
                                  },
                                  "entityType": "audit_info",
                                  "eventType": "EDIT",
                                  "extractedFields": {},
                                  "groupEventType": "",
                                  "id": "7461",
                                  "version": "2",
                                  "realmId": "0000000000",
                                  "intuitTid": "",
                                  "isGroup": false,
                                  "idempotenceKey": "audittxn_historic_0000000000_7461_0_1705014412580",
                                  "documentIsComplete": "true"
                                },
                                "when": {
                                  "createdDate": "2018-02-23T00:02:42.000Z",
                                  "updatedDate": "2018-02-23T00:02:42.000Z"
                                },
                                "where": {
                                  "deviceId": "",
                                  "ipAddress": "",
                                  "userAgent": ""
                                },
                                "who": {
                                  "userId": "1388896660",
                                  "accountant": "{\"firmId\":\"0000000001\",\"firmName\":\"Cedar Lane Recording Studios LLC\",\"accountantName\":\"dana@cedarlanestudios. null\"}"
                                }
                              },
                              {
                                "what": {
                                  "defaultEventDescription": "",
                                  "entity": {
                                    "TX_TYPE_ID": "4",
                                    "LIST_TYPE_ID": "7",
                                    "ELEMENTID": "7461",
                                    "TRANSACTION": {
                                      "date": "2017-06-19",
                                      "homeAmount": 300.0,
                                      "metadata": {
                                        "createdByUserId": "1388896660",
                                        "created": "2018-02-14T00:57:27Z",
                                        "modifiedByAppId": "System",
                                        "modified": "2018-02-23T00:02:31Z",
                                        "createdByAppId": "System",
                                        "modifiedByUserId": "1388896660"
                                      },
                                      "addresses": [],
                                      "customFields": [],
                                      "tagIds": [],
                                      "shippingInfo": {},
                                      "dueDate": "2017-06-19",
                                      "externalTransactionReferences": [],
                                      "type": "INVOICE",
                                      "isModifiedInClosedPeriod": false,
                                      "balance": 300.0,
                                      "referenceNumber": "1755",
                                      "purchaseOrderInfo": {},
                                      "journalEntryInfo": {
                                        "isAdjusting": false
                                      },
                                      "currency": {
                                        "currencyType": "USD",
                                        "exchangeRate": {
                                          "type": "ABSOLUTE",
                                          "value": 1.0
                                        }
                                      },
                                      "estimateInfo": {},
                                      "voided": false,
                                      "id": "7461",
                                      "sourceEntityVersion": 4,
                                      "lines": [
                                        {
                                          "homeAmount": 300.0,
                                          "deferred": false,
                                          "amount": 300.0,
                                          "netAmount": 0.0,
                                          "isModifiedInClosedPeriod": false,
                                          "accountReceivablePaidState": "NEEDS_TO_BE",
                                          "sequence": 0,
                                          "accountId": "82",
                                          "lineOrder": 0,
                                          "referenceNumber": "1755",
                                          "otherAccountId": "138",
                                          "userEnteredAmount": 300.0,
                                          "userEnteredHomeAmount": 300.0,
                                          "customerId": "773",
                                          "isInventoryCostingLine": false,
                                          "currency": {
                                            "currencyType": "USD",
                                            "exchangeRate": {
                                              "type": "ABSOLUTE",
                                              "value": 1.0
                                            }
                                          },
                                          "taxAmount": 0.0,
                                          "isForexGainLossLine": false,
                                          "openBalance": 300.0
                                        },
                                        {
                                          "homeAmount": -300.0,
                                          "deferred": false,
                                          "amount": -300.0,
                                          "quantity": 1.0,
                                          "productId": "65",
                                          "netAmount": 0.0,
                                          "type": "PRODUCT",
                                          "isModifiedInClosedPeriod": false,
                                          "sequence": 1,
                                          "accountId": "138",
                                          "lineOrder": 1,
                                          "rate": {
                                            "type": "ABSOLUTE",
                                            "value": 300.0
                                          },
                                          "otherAccountId": "82",
                                          "userEnteredAmount": 300.0,
                                          "userEnteredHomeAmount": 300.0,
                                          "customerId": "773",
                                          "isInventoryCostingLine": false,
                                          "currency": {
                                            "currencyType": "USD",
                                            "exchangeRate": {
                                              "type": "ABSOLUTE",
                                              "value": 1.0
                                            }
                                          },
                                          "taxAmount": 0.0,
                                          "isForexGainLossLine": false,
                                          "openBalance": 0.0
                                        }
                                      ],
                                      "merchantAccountServiceInfo": {
                                        "amount": 0.0
                                      },
                                      "amount": 300.0,
                                      "deliveryInfo": {
                                        "deliveryType": "DONT"
                                      },
                                      "contactId": "773",
                                      "active": true,
                                      "nonPostingTransactionInfo": {},
                                      "version": 2,
                                      "accountReceivablePaidState": "NEEDS_TO_BE",
                                      "accountId": "82",
                                      "companyId": "0000000000",
                                      "salesPrintState": "NEEDS_TO_BE",
                                      "customFieldValues": []
                                    },
                                    "AUDIT_DATE_TIME": "2018-02-22 16:02:31",
                                    "AUDIT_ID": "0000000000-7461-2-0-1519344151",
                                    "op_ts": "2018-02-22 16:02:31.000000",
                                    "LAST_MODIFIED_UTC": "2018-02-23 00:02:31.000000000",
                                    "COMPANY_ID": "0000000000"
                                  },
                                  "entityType": "audit_info_system",
                                  "extractedFields": {},
                                  "groupEventType": "",
                                  "id": "7461",
                                  "version": "",
                                  "realmId": "0000000000",
                                  "intuitTid": "",
                                  "isGroup": false,
                                  "idempotenceKey": "audittxn_historic_0000000000_7461_0_1705014412580",
                                  "documentIsComplete": "true"
                                },
                                "when": {
                                  "createdDate": "2018-02-23T00:02:31.000Z",
                                  "updatedDate": "2018-02-23T00:02:31.000Z"
                                },
                                "where": {
                                  "deviceId": "",
                                  "ipAddress": "",
                                  "userAgent": ""
                                },
                                "who": {
                                  "accountant": "{}"
                                }
                              },
                              {
                                "what": {
                                  "defaultEventDescription": "",
                                  "entity": {
                                    "TX_TYPE_ID": "4",
                                    "LIST_TYPE_ID": "7",
                                    "ELEMENTID": "7461",
                                    "TRANSACTION": {
                                      "date": "2017-06-19",
                                      "homeAmount": 300.0,
                                      "metadata": {
                                        "createdByUserId": "1388896660",
                                        "created": "2018-02-14T00:57:27Z",
                                        "modifiedByAppId": "System",
                                        "modified": "2018-02-14T00:57:39Z",
                                        "createdByAppId": "System",
                                        "modifiedByUserId": "1388896660"
                                      },
                                      "addresses": [],
                                      "customFields": [],
                                      "tagIds": [],
                                      "shippingInfo": {},
                                      "dueDate": "2017-06-19",
                                      "externalTransactionReferences": [],
                                      "type": "INVOICE",
                                      "isModifiedInClosedPeriod": false,
                                      "balance": 0.0,
                                      "referenceNumber": "1755",
                                      "purchaseOrderInfo": {},
                                      "journalEntryInfo": {
                                        "isAdjusting": false
                                      },
                                      "currency": {
                                        "currencyType": "USD",
                                        "exchangeRate": {
                                          "type": "ABSOLUTE",
                                          "value": 1.0
                                        }
                                      },
                                      "estimateInfo": {},
                                      "voided": false,
                                      "id": "7461",
                                      "sourceEntityVersion": 4,
                                      "lines": [
                                        {
                                          "homeAmount": 300.0,
                                          "deferred": false,
                                          "amount": 300.0,
                                          "netAmount": 0.0,
                                          "isModifiedInClosedPeriod": false,
                                          "accountReceivablePaidState": "HAS_BEEN",
                                          "sequence": 0,
                                          "accountId": "82",
                                          "lineOrder": 0,
                                          "referenceNumber": "1755",
                                          "otherAccountId": "138",
                                          "userEnteredAmount": 300.0,
                                          "userEnteredHomeAmount": 300.0,
                                          "customerId": "773",
                                          "isInventoryCostingLine": false,
                                          "currency": {
                                            "currencyType": "USD",
                                            "exchangeRate": {
                                              "type": "ABSOLUTE",
                                              "value": 1.0
                                            }
                                          },
                                          "taxAmount": 0.0,
                                          "isForexGainLossLine": false,
                                          "openBalance": 0.0
                                        },
                                        {
                                          "homeAmount": -300.0,
                                          "deferred": false,
                                          "amount": -300.0,
                                          "quantity": 1.0,
                                          "productId": "65",
                                          "netAmount": 0.0,
                                          "type": "PRODUCT",
                                          "isModifiedInClosedPeriod": false,
                                          "sequence": 1,
                                          "accountId": "138",
                                          "lineOrder": 1,
                                          "rate": {
                                            "type": "ABSOLUTE",
                                            "value": 300.0
                                          },
                                          "otherAccountId": "82",
                                          "userEnteredAmount": 300.0,
                                          "userEnteredHomeAmount": 300.0,
                                          "customerId": "773",
                                          "isInventoryCostingLine": false,
                                          "currency": {
                                            "currencyType": "USD",
                                            "exchangeRate": {
                                              "type": "ABSOLUTE",
                                              "value": 1.0
                                            }
                                          },
                                          "taxAmount": 0.0,
                                          "isForexGainLossLine": false,
                                          "openBalance": 0.0
                                        }
                                      ],
                                      "merchantAccountServiceInfo": {
                                        "amount": 0.0
                                      },
                                      "amount": 300.0,
                                      "deliveryInfo": {
                                        "deliveryType": "DONT"
                                      },
                                      "contactId": "773",
                                      "active": true,
                                      "nonPostingTransactionInfo": {},
                                      "version": 1,
                                      "accountReceivablePaidState": "HAS_BEEN",
                                      "accountId": "82",
                                      "companyId": "0000000000",
                                      "salesPrintState": "NEEDS_TO_BE",
                                      "customFieldValues": []
                                    },
                                    "AUDIT_DATE_TIME": "2018-02-13 16:57:39",
                                    "AUDIT_ID": "0000000000-7461-3-0-1518569859",
                                    "op_ts": "2018-02-13 16:57:39.000000",
                                    "LAST_MODIFIED_UTC": "2018-02-14 00:57:39.000000000",
                                    "COMPANY_ID": "0000000000"
                                  },
                                  "entityType": "audit_info_system",
                                  "extractedFields": {},
                                  "groupEventType": "",
                                  "id": "7461",
                                  "version": "",
                                  "realmId": "0000000000",
                                  "intuitTid": "",
                                  "isGroup": false,
                                  "idempotenceKey": "audittxn_historic_0000000000_7461_0_1705014412580",
                                  "documentIsComplete": "true"
                                },
                                "when": {
                                  "createdDate": "2018-02-14T00:57:39.000Z",
                                  "updatedDate": "2018-02-14T00:57:39.000Z"
                                },
                                "where": {
                                  "deviceId": "",
                                  "ipAddress": "",
                                  "userAgent": ""
                                },
                                "who": {
                                  "accountant": "{}"
                                }
                              },
                              {
                                "what": {
                                  "defaultEventDescription": "",
                                  "entity": {
                                    "AGENT_ID": "1332518575",
                                    "TX_TYPE_ID": "4",
                                    "LIST_TYPE_ID": "7",
                                    "USER_ID": "1388896660",
                                    "TX_AMOUNT": "300.0000000",
                                    "TRANSACTION": {
                                      "date": "2017-06-19",
                                      "homeAmount": 300.0,
                                      "metadata": {
                                        "auditId": "2500000002625513106",
                                        "createdByUserId": "1388896660",
                                        "auditDateTime": "2018-02-13T16:57:27",
                                        "created": "2018-02-14T00:57:27Z",
                                        "modifiedByAppId": "System",
                                        "modified": "2018-02-14T00:57:27Z",
                                        "createdByAppId": "System",
                                        "modifiedByUserId": "1388896660"
                                      },
                                      "addresses": [],
                                      "customFields": [],
                                      "tagIds": [],
                                      "shippingInfo": {},
                                      "dueDate": "2017-06-19",
                                      "externalTransactionReferences": [],
                                      "type": "INVOICE",
                                      "isModifiedInClosedPeriod": false,
                                      "balance": 300.0,
                                      "referenceNumber": "1755",
                                      "purchaseOrderInfo": {},
                                      "journalEntryInfo": {
                                        "isAdjusting": false
                                      },
                                      "currency": {
                                        "currencyType": "USD",
                                        "exchangeRate": {
                                          "type": "ABSOLUTE",
                                          "value": 1.0
                                        }
                                      },
                                      "estimateInfo": {},
                                      "voided": false,
                                      "id": "7461",
                                      "sourceEntityVersion": 4,
                                      "lines": [
                                        {
                                          "homeAmount": 300.0,
                                          "deferred": false,
                                          "amount": 300.0,
                                          "netAmount": 0.0,
                                          "isModifiedInClosedPeriod": false,
                                          "accountReceivablePaidState": "NEEDS_TO_BE",
                                          "sequence": 0,
                                          "accountId": "82",
                                          "lineOrder": 0,
                                          "referenceNumber": "1755",
                                          "otherAccountId": "138",
                                          "userEnteredAmount": 300.0,
                                          "userEnteredHomeAmount": 300.0,
                                          "customerId": "773",
                                          "isInventoryCostingLine": false,
                                          "currency": {
                                            "currencyType": "USD",
                                            "exchangeRate": {
                                              "type": "ABSOLUTE",
                                              "value": 1.0
                                            }
                                          },
                                          "taxAmount": 0.0,
                                          "isForexGainLossLine": false,
                                          "openBalance": 300.0
                                        },
                                        {
                                          "homeAmount": -300.0,
                                          "deferred": false,
                                          "amount": -300.0,
                                          "quantity": 1.0,
                                          "productId": "65",
                                          "netAmount": 0.0,
                                          "type": "PRODUCT",
                                          "isModifiedInClosedPeriod": false,
                                          "sequence": 1,
                                          "accountId": "138",
                                          "lineOrder": 1,
                                          "rate": {
                                            "type": "ABSOLUTE",
                                            "value": 300.0
                                          },
                                          "otherAccountId": "82",
                                          "userEnteredAmount": 300.0,
                                          "userEnteredHomeAmount": 300.0,
                                          "customerId": "773",
                                          "isInventoryCostingLine": false,
                                          "currency": {
                                            "currencyType": "USD",
                                            "exchangeRate": {
                                              "type": "ABSOLUTE",
                                              "value": 1.0
                                            }
                                          },
                                          "taxAmount": 0.0,
                                          "isForexGainLossLine": false,
                                          "openBalance": 0.0
                                        }
                                      ],
                                      "merchantAccountServiceInfo": {
                                        "amount": 0.0
                                      },
                                      "amount": 300.0,
                                      "deliveryInfo": {
                                        "deliveryType": "DONT"
                                      },
                                      "contactId": "773",
                                      "active": true,
                                      "nonPostingTransactionInfo": {},
                                      "version": 0,
                                      "accountReceivablePaidState": "NEEDS_TO_BE",
                                      "accountId": "82",
                                      "companyId": "0000000000",
                                      "salesPrintState": "NEEDS_TO_BE",
                                      "customFieldValues": []
                                    },
                                    "ADDITIONAL_INFO": "{\"accountantName\":\"dana@cedarlanestudios. null\",\"firmName\":\"Cedar Lane Recording Studios LLC\",\"firmId\":\"0000000001\"}",
                                    "AUDIT_ID": "2500000002625513106",
                                    "DOC_NUM": "1755",
                                    "op_ts": "2018-02-13 16:57:27.000000",
                                    "TX_NAME": "Daniel Forrest Cust",
                                    "ACTION_TYPE_ID": "3",
                                    "ELEMENTID": "7461",
                                    "TX_CURRENCY_TYPE": "1",
                                    "TX_DATE": "2017-06-19 00:00:00",
                                    "AUDIT_DATE_TIME": "2018-02-13 16:57:27",
                                    "TX_ACCOUNT": "1100 Accounts Receivable",
                                    "COMPANY_ID": "0000000000"
                                  },
                                  "entityType": "audit_info",
                                  "eventType": "ADD",
                                  "extractedFields": {},
                                  "groupEventType": "",
                                  "id": "7461",
                                  "version": "2",
                                  "realmId": "0000000000",
                                  "intuitTid": "",
                                  "isGroup": false,
                                  "idempotenceKey": "audittxn_historic_0000000000_7461_0_1705014412580",
                                  "documentIsComplete": "true"
                                },
                                "when": {
                                  "createdDate": "2018-02-14T00:57:27.000Z",
                                  "updatedDate": "2018-02-14T00:57:27.000Z"
                                },
                                "where": {
                                  "deviceId": "",
                                  "ipAddress": "",
                                  "userAgent": ""
                                },
                                "who": {
                                  "userId": "1388896660",
                                  "accountant": "{\"firmId\":\"0000000001\",\"firmName\":\"Cedar Lane Recording Studios LLC\",\"accountantName\":\"dana@cedarlanestudios. null\"}"
                                }
                              }
                            ],
                            "pageInfo": {
                              "totalLogs": 6,
                              "startIndex": 0,
                              "size": 100
                            }
                          }
                          """.as[AuditRecords].value

  val auditRecords: AuditRecords =
    json"""
      {
  "logs": [
    {
      "what": {
        "defaultEventDescription": "",
        "entity": {
          "AGENT_ID": "1332518575",
          "TX_TYPE_ID": "4",
          "LIST_TYPE_ID": "7",
          "USER_ID": "1388896660",
          "TX_AMOUNT": "210.0000000",
          "ADDITIONAL_INFO": "{\"firmId\":\"0000000001\",\"firmName\":\"Dana Kirkland\",\"rethink\":false,\"accountantName\":\"Dana Kirkland\"}",
          "AUDIT_ID": "100393964",
          "DOC_NUM": "1758",
          "CONTEXT_INFORMATION": "{\"intuitTid\":\"1-6636578f-15eb36af6a4aa737672928df\",\"locale\":\"US\",\"userAgent\":\"V3DotNetSDK4.0.0.0\",\"remoteAddress\":\"203.0.113.14\",\"span\":null,\"trace\":null,\"originalAssetId\":null,\"originalAssetAlias\":null,\"qboAuditEnabled\":true,\"language\":\"en\"}",
          "TX_NAME": "Aaron Pruitt",
          "ACTION_TYPE_ID": "5",
          "ELEMENTID": "31645",
          "TX_CURRENCY_TYPE": "1",
          "TX_DATE": "2017-06-20",
          "op_type": "I",
          "AUDIT_DATE_TIME": "2024-05-04 08:43:11",
          "APP_ASSET_ID": "3821321876121796053",
          "TX_ACCOUNT": "1100 Accounts Receivable",
          "LAST_MODIFIED_UTC": "2024-05-04 15:43:11.399000000",
          "COMPANY_ID": "0000000000"
        },
        "entityType": "audit_info",
        "eventType": "DELETE",
        "extractedFields": {},
        "groupEventType": "",
        "id": "31645",
        "version": "2",
        "realmId": "0000000000",
        "intuitTid": "1-6636578f-15eb36af6a4aa737672928df",
        "isGroup": false,
        "idempotenceKey": "25_audit_b8c73e825d2dd6d66c44883fe2785a69",
        "documentIsComplete": "true"
      },
      "when": {
        "createdDate": "2024-05-04T15:43:11.399Z",
        "updatedDate": "2024-05-04T15:43:11.399Z"
      },
      "where": {
        "deviceId": "",
        "ipAddress": "",
        "userAgent": ""
      },
      "who": {
        "userId": "1388896660",
        "accountant": "{\"firmId\":\"0000000001\",\"firmName\":\"Dana Kirkland\",\"accountantName\":\"Dana Kirkland\"}"
      }
    },
    {
      "what": {
        "defaultEventDescription": "",
        "entity": {
          "TX_TYPE_ID": "4",
          "LIST_TYPE_ID": "7",
          "ELEMENTID": "31645",
          "TRANSACTION": {
            "date": "2017-06-20",
            "homeAmount": 210.0,
            "homeCostAmount": 0.0,
            "metadata": {
              "createdByUserId": "1388896660",
              "monolithTransactionChunked": false,
              "created": "2024-05-04T06:51:02.125Z",
              "modifiedByAppId": "System",
              "modified": "2024-05-04T06:51:04.145Z",
              "clusterId": 25,
              "createdByAppId": "3821321876121796053",
              "modifiedByUserId": "1388896660",
              "csn": "347099799"
            },
            "addresses": [],
            "customFields": [],
            "tagIds": [],
            "shippingInfo": {},
            "dueDate": "2017-06-20",
            "externalTransactionReferences": [],
            "type": "INVOICE",
            "isModifiedInClosedPeriod": false,
            "balance": 0.0,
            "referenceNumber": "1758",
            "purchaseOrderInfo": {},
            "journalEntryInfo": {
              "isAdjusting": false
            },
            "currency": {
              "currencyType": "USD",
              "exchangeRate": {
                "type": "ABSOLUTE",
                "value": 1.0
              }
            },
            "estimateInfo": {},
            "voided": false,
            "links": {
              "paymentLinks": [
                {
                  "amount": 210.0,
                  "linkId": "11582036",
                  "linkType": "AR",
                  "id": "11582036-CREDIT",
                  "transactionId": "31646",
                  "transactionSequence": 1,
                  "createDateTime": "2024-05-03T23:51:04",
                  "sourceColumn": "CREDIT"
                },
                {
                  "amount": 210.0,
                  "linkId": "11582036",
                  "linkType": "AR",
                  "id": "11582036-PAYMENT",
                  "transactionId": "31646",
                  "createDateTime": "2024-05-03T23:51:04",
                  "sourceColumn": "PAYMENT"
                }
              ],
              "headerLinks": []
            },
            "id": "31645",
            "sourceEntityVersion": 1,
            "lines": [
              {
                "homeAmount": 210.0,
                "deferred": false,
                "homeCostAmount": 0.0,
                "isModifiedInClosedPeriod": false,
                "remainingAmount": 0.0,
                "customExtensionValues": [],
                "paidDate": "2017-06-20",
                "referenceNumber": "1758",
                "otherAccountId": "138",
                "customerId": "664",
                "inclusiveAmount": 0.0,
                "currency": {
                  "currencyType": "USD",
                  "exchangeRate": {
                    "type": "ABSOLUTE",
                    "value": 1.0
                  }
                },
                "id": "0",
                "subTotalAmount": 0.0,
                "amount": 210.0,
                "netAmount": 0.0,
                "costAmount": 0.0,
                "taxCodeId": 3,
                "accountReceivablePaidState": "HAS_BEEN",
                "transactionId": "31645",
                "specialTaxOpenBalance": 0.0,
                "sequence": 0,
                "accountId": "82",
                "lineOrder": 0,
                "userEnteredAmount": 210.0,
                "userEnteredHomeAmount": 210.0,
                "isInventoryCostingLine": false,
                "taxOverrideDeltaAmount": 0.0,
                "lastModified": "2024-05-04T06:51:03.983784Z",
                "taxAmount": 0.0,
                "isForexGainLossLine": false,
                "openBalance": 0.0
              },
              {
                "homeAmount": -210.0,
                "deferred": false,
                "homeCostAmount": 0.0,
                "description": "Service Fee",
                "type": "PRODUCT",
                "isModifiedInClosedPeriod": false,
                "specialTaxType": "NONE",
                "remainingAmount": 0.0,
                "customExtensionValues": [],
                "otherAccountId": "82",
                "customerId": "664",
                "inclusiveAmount": 0.0,
                "currency": {
                  "currencyType": "USD",
                  "exchangeRate": {
                    "type": "ABSOLUTE",
                    "value": 1.0
                  }
                },
                "id": "1",
                "subTotalAmount": 0.0,
                "amount": -210.0,
                "quantity": 1.0,
                "productId": "498",
                "netAmount": 0.0,
                "costAmount": 0.0,
                "taxCodeId": 3,
                "transactionId": "31645",
                "specialTaxOpenBalance": 0.0,
                "sequence": 1,
                "accountId": "138",
                "lineOrder": 1,
                "userEnteredAmount": 210.0,
                "userEnteredHomeAmount": 210.0,
                "isInventoryCostingLine": false,
                "taxOverrideDeltaAmount": 0.0,
                "lastModified": "2024-05-04T06:51:01.978484Z",
                "taxAmount": 0.0,
                "isForexGainLossLine": false,
                "openBalance": 0.0
              },
              {
                "homeAmount": 0.0,
                "deferred": false,
                "homeCostAmount": 0.0,
                "isModifiedInClosedPeriod": false,
                "detailType": "TAX",
                "specialTaxType": "NONE",
                "remainingAmount": 0.0,
                "customExtensionValues": [],
                "rate": {
                  "type": "PERCENTAGE",
                  "value": 0.5
                },
                "otherAccountId": "82",
                "customerId": "664",
                "inclusiveAmount": 0.0,
                "currency": {
                  "currencyType": "USD",
                  "exchangeRate": {
                    "type": "ABSOLUTE",
                    "value": 1.0
                  }
                },
                "id": "2",
                "taxRateId": 3,
                "subTotalAmount": 0.0,
                "amount": 0.0,
                "netAmount": 0.0,
                "costAmount": 0.0,
                "clearState": "NEEDS_TO_BE",
                "transactionId": "31645",
                "specialTaxOpenBalance": 0.0,
                "sequence": 2,
                "accountId": "261",
                "lineOrder": 2,
                "userEnteredAmount": 0.0,
                "userEnteredHomeAmount": 0.0,
                "isInventoryCostingLine": false,
                "taxOverrideDeltaAmount": 0.0,
                "lastModified": "2024-05-04T06:51:01.978484Z",
                "taxAmount": 0.0,
                "isForexGainLossLine": false,
                "openBalance": 0.0
              },
              {
                "homeAmount": 0.0,
                "deferred": false,
                "homeCostAmount": 0.0,
                "isModifiedInClosedPeriod": false,
                "detailType": "TAX",
                "specialTaxType": "NONE",
                "remainingAmount": 0.0,
                "customExtensionValues": [],
                "rate": {
                  "type": "PERCENTAGE",
                  "value": 0.5
                },
                "otherAccountId": "82",
                "customerId": "664",
                "inclusiveAmount": 0.0,
                "currency": {
                  "currencyType": "USD",
                  "exchangeRate": {
                    "type": "ABSOLUTE",
                    "value": 1.0
                  }
                },
                "id": "3",
                "taxRateId": 5,
                "subTotalAmount": 0.0,
                "amount": 0.0,
                "netAmount": 0.0,
                "costAmount": 0.0,
                "clearState": "NEEDS_TO_BE",
                "transactionId": "31645",
                "specialTaxOpenBalance": 0.0,
                "sequence": 3,
                "accountId": "261",
                "lineOrder": 3,
                "userEnteredAmount": 0.0,
                "userEnteredHomeAmount": 0.0,
                "isInventoryCostingLine": false,
                "taxOverrideDeltaAmount": 0.0,
                "lastModified": "2024-05-04T06:51:01.978484Z",
                "taxAmount": 0.0,
                "isForexGainLossLine": false,
                "openBalance": 0.0
              },
              {
                "homeAmount": 0.0,
                "deferred": false,
                "homeCostAmount": 0.0,
                "isModifiedInClosedPeriod": false,
                "detailType": "TAX",
                "specialTaxType": "NONE",
                "remainingAmount": 0.0,
                "customExtensionValues": [],
                "rate": {
                  "type": "PERCENTAGE",
                  "value": 1.0
                },
                "otherAccountId": "82",
                "customerId": "664",
                "inclusiveAmount": 0.0,
                "currency": {
                  "currencyType": "USD",
                  "exchangeRate": {
                    "type": "ABSOLUTE",
                    "value": 1.0
                  }
                },
                "id": "4",
                "taxRateId": 4,
                "subTotalAmount": 0.0,
                "amount": 0.0,
                "netAmount": 0.0,
                "costAmount": 0.0,
                "clearState": "NEEDS_TO_BE",
                "transactionId": "31645",
                "specialTaxOpenBalance": 0.0,
                "sequence": 4,
                "accountId": "261",
                "lineOrder": 4,
                "userEnteredAmount": 0.0,
                "userEnteredHomeAmount": 0.0,
                "isInventoryCostingLine": false,
                "taxOverrideDeltaAmount": 0.0,
                "lastModified": "2024-05-04T06:51:01.978484Z",
                "taxAmount": 0.0,
                "isForexGainLossLine": false,
                "openBalance": 0.0
              },
              {
                "homeAmount": 0.0,
                "deferred": false,
                "homeCostAmount": 0.0,
                "isModifiedInClosedPeriod": false,
                "detailType": "TAX",
                "specialTaxType": "NONE",
                "remainingAmount": 0.0,
                "customExtensionValues": [],
                "rate": {
                  "type": "PERCENTAGE",
                  "value": 6.25
                },
                "otherAccountId": "82",
                "customerId": "664",
                "inclusiveAmount": 0.0,
                "currency": {
                  "currencyType": "USD",
                  "exchangeRate": {
                    "type": "ABSOLUTE",
                    "value": 1.0
                  }
                },
                "id": "5",
                "taxRateId": 2,
                "subTotalAmount": 0.0,
                "amount": 0.0,
                "netAmount": 0.0,
                "costAmount": 0.0,
                "clearState": "NEEDS_TO_BE",
                "transactionId": "31645",
                "specialTaxOpenBalance": 0.0,
                "sequence": 5,
                "accountId": "261",
                "lineOrder": 5,
                "userEnteredAmount": 0.0,
                "userEnteredHomeAmount": 0.0,
                "isInventoryCostingLine": false,
                "taxOverrideDeltaAmount": 0.0,
                "lastModified": "2024-05-04T06:51:01.978484Z",
                "taxAmount": 0.0,
                "isForexGainLossLine": false,
                "openBalance": 0.0
              }
            ],
            "email": "apruitt742@example.com",
            "merchantAccountServiceInfo": {
              "amount": 0.0
            },
            "amount": 210.0,
            "deliveryInfo": {},
            "contactId": "664",
            "netAmount": 0.0,
            "approval": {},
            "active": true,
            "costAmount": 0.0,
            "nonPostingTransactionInfo": {},
            "version": 1,
            "accountReceivablePaidState": "HAS_BEEN",
            "accountId": "82",
            "companyId": "0000000000",
            "customFieldValues": [],
            "exceptionFlag": false,
            "lastModified": "2024-05-04T06:51:03.983784Z",
            "indirectTaxInfo": {
              "taxAmount": 0.0
            }
          },
          "AUDIT_DATE_TIME": "2024-05-03 23:51:04",
          "AUDIT_ID": "347099799-25-31645",
          "op_ts": "2024-05-03 23:51:04.145000",
          "LAST_MODIFIED_UTC": "2024-05-04 06:51:04.145000000",
          "COMPANY_ID": "0000000000"
        },
        "entityType": "audit_info_system",
        "extractedFields": {},
        "groupEventType": "",
        "id": "31645",
        "version": "",
        "realmId": "0000000000",
        "intuitTid": "1-6635dad7-2802b8370ffd51c40f4696d6",
        "isGroup": false,
        "idempotenceKey": "2f099875-9765-4f34-8592-246beec84ee6",
        "documentIsComplete": "true"
      },
      "when": {
        "createdDate": "2024-05-04T06:51:04.145Z",
        "updatedDate": "2024-05-04T06:51:04.145Z"
      },
      "where": {
        "deviceId": "",
        "ipAddress": "",
        "userAgent": ""
      },
      "who": {
        "accountant": "{}"
      }
    },
    {
      "what": {
        "defaultEventDescription": "",
        "entity": {
          "AGENT_ID": "1332518575",
          "TX_TYPE_ID": "4",
          "LIST_TYPE_ID": "7",
          "USER_ID": "1388896660",
          "TX_AMOUNT": "210.0000000",
          "TRANSACTION": {
            "date": "2017-06-20",
            "homeAmount": 210.0,
            "homeCostAmount": 0.0,
            "metadata": {
              "auditId": "99962355",
              "createdByUserId": "1388896660",
              "monolithTransactionChunked": false,
              "auditDateTime": "2024-05-03T23:51:02",
              "created": "2024-05-04T06:51:02.125Z",
              "modifiedByAppId": "3821321876121796053",
              "modified": "2024-05-04T06:51:02.125Z",
              "clusterId": 25,
              "createdByAppId": "3821321876121796053",
              "modifiedByUserId": "1388896660",
              "csn": "347099653"
            },
            "addresses": [],
            "customFields": [],
            "tagIds": [],
            "shippingInfo": {},
            "dueDate": "2017-06-20",
            "externalTransactionReferences": [],
            "type": "INVOICE",
            "isModifiedInClosedPeriod": false,
            "balance": 210.0,
            "referenceNumber": "1758",
            "purchaseOrderInfo": {},
            "journalEntryInfo": {
              "isAdjusting": false
            },
            "currency": {
              "currencyType": "USD",
              "exchangeRate": {
                "type": "ABSOLUTE",
                "value": 1.0
              }
            },
            "estimateInfo": {},
            "voided": false,
            "id": "31645",
            "sourceEntityVersion": 0,
            "lines": [
              {
                "homeAmount": 210.0,
                "deferred": false,
                "homeCostAmount": 0.0,
                "isModifiedInClosedPeriod": false,
                "remainingAmount": 0.0,
                "customExtensionValues": [],
                "referenceNumber": "1758",
                "otherAccountId": "138",
                "customerId": "664",
                "inclusiveAmount": 0.0,
                "currency": {
                  "currencyType": "USD",
                  "exchangeRate": {
                    "type": "ABSOLUTE",
                    "value": 1.0
                  }
                },
                "id": "0",
                "subTotalAmount": 0.0,
                "amount": 210.0,
                "netAmount": 0.0,
                "costAmount": 0.0,
                "taxCodeId": 3,
                "accountReceivablePaidState": "NEEDS_TO_BE",
                "transactionId": "31645",
                "specialTaxOpenBalance": 0.0,
                "sequence": 0,
                "accountId": "82",
                "lineOrder": 0,
                "userEnteredAmount": 210.0,
                "userEnteredHomeAmount": 210.0,
                "isInventoryCostingLine": false,
                "taxOverrideDeltaAmount": 0.0,
                "lastModified": "2024-05-04T06:51:01.978484Z",
                "taxAmount": 0.0,
                "isForexGainLossLine": false,
                "openBalance": 210.0
              },
              {
                "homeAmount": -210.0,
                "deferred": false,
                "homeCostAmount": 0.0,
                "description": "Service Fee",
                "type": "PRODUCT",
                "isModifiedInClosedPeriod": false,
                "specialTaxType": "NONE",
                "remainingAmount": 0.0,
                "customExtensionValues": [],
                "otherAccountId": "82",
                "customerId": "664",
                "inclusiveAmount": 0.0,
                "currency": {
                  "currencyType": "USD",
                  "exchangeRate": {
                    "type": "ABSOLUTE",
                    "value": 1.0
                  }
                },
                "id": "1",
                "subTotalAmount": 0.0,
                "amount": -210.0,
                "quantity": 1.0,
                "productId": "498",
                "netAmount": 0.0,
                "costAmount": 0.0,
                "taxCodeId": 3,
                "transactionId": "31645",
                "specialTaxOpenBalance": 0.0,
                "sequence": 1,
                "accountId": "138",
                "lineOrder": 1,
                "userEnteredAmount": 210.0,
                "userEnteredHomeAmount": 210.0,
                "isInventoryCostingLine": false,
                "taxOverrideDeltaAmount": 0.0,
                "lastModified": "2024-05-04T06:51:01.978484Z",
                "taxAmount": 0.0,
                "isForexGainLossLine": false,
                "openBalance": 0.0
              },
              {
                "homeAmount": 0.0,
                "deferred": false,
                "homeCostAmount": 0.0,
                "isModifiedInClosedPeriod": false,
                "detailType": "TAX",
                "specialTaxType": "NONE",
                "remainingAmount": 0.0,
                "customExtensionValues": [],
                "rate": {
                  "type": "PERCENTAGE",
                  "value": 0.5
                },
                "otherAccountId": "82",
                "customerId": "664",
                "inclusiveAmount": 0.0,
                "currency": {
                  "currencyType": "USD",
                  "exchangeRate": {
                    "type": "ABSOLUTE",
                    "value": 1.0
                  }
                },
                "id": "2",
                "taxRateId": 3,
                "subTotalAmount": 0.0,
                "amount": 0.0,
                "netAmount": 0.0,
                "costAmount": 0.0,
                "clearState": "NEEDS_TO_BE",
                "transactionId": "31645",
                "specialTaxOpenBalance": 0.0,
                "sequence": 2,
                "accountId": "261",
                "lineOrder": 2,
                "userEnteredAmount": 0.0,
                "userEnteredHomeAmount": 0.0,
                "isInventoryCostingLine": false,
                "taxOverrideDeltaAmount": 0.0,
                "lastModified": "2024-05-04T06:51:01.978484Z",
                "taxAmount": 0.0,
                "isForexGainLossLine": false,
                "openBalance": 0.0
              },
              {
                "homeAmount": 0.0,
                "deferred": false,
                "homeCostAmount": 0.0,
                "isModifiedInClosedPeriod": false,
                "detailType": "TAX",
                "specialTaxType": "NONE",
                "remainingAmount": 0.0,
                "customExtensionValues": [],
                "rate": {
                  "type": "PERCENTAGE",
                  "value": 0.5
                },
                "otherAccountId": "82",
                "customerId": "664",
                "inclusiveAmount": 0.0,
                "currency": {
                  "currencyType": "USD",
                  "exchangeRate": {
                    "type": "ABSOLUTE",
                    "value": 1.0
                  }
                },
                "id": "3",
                "taxRateId": 5,
                "subTotalAmount": 0.0,
                "amount": 0.0,
                "netAmount": 0.0,
                "costAmount": 0.0,
                "clearState": "NEEDS_TO_BE",
                "transactionId": "31645",
                "specialTaxOpenBalance": 0.0,
                "sequence": 3,
                "accountId": "261",
                "lineOrder": 3,
                "userEnteredAmount": 0.0,
                "userEnteredHomeAmount": 0.0,
                "isInventoryCostingLine": false,
                "taxOverrideDeltaAmount": 0.0,
                "lastModified": "2024-05-04T06:51:01.978484Z",
                "taxAmount": 0.0,
                "isForexGainLossLine": false,
                "openBalance": 0.0
              },
              {
                "homeAmount": 0.0,
                "deferred": false,
                "homeCostAmount": 0.0,
                "isModifiedInClosedPeriod": false,
                "detailType": "TAX",
                "specialTaxType": "NONE",
                "remainingAmount": 0.0,
                "customExtensionValues": [],
                "rate": {
                  "type": "PERCENTAGE",
                  "value": 1.0
                },
                "otherAccountId": "82",
                "customerId": "664",
                "inclusiveAmount": 0.0,
                "currency": {
                  "currencyType": "USD",
                  "exchangeRate": {
                    "type": "ABSOLUTE",
                    "value": 1.0
                  }
                },
                "id": "4",
                "taxRateId": 4,
                "subTotalAmount": 0.0,
                "amount": 0.0,
                "netAmount": 0.0,
                "costAmount": 0.0,
                "clearState": "NEEDS_TO_BE",
                "transactionId": "31645",
                "specialTaxOpenBalance": 0.0,
                "sequence": 4,
                "accountId": "261",
                "lineOrder": 4,
                "userEnteredAmount": 0.0,
                "userEnteredHomeAmount": 0.0,
                "isInventoryCostingLine": false,
                "taxOverrideDeltaAmount": 0.0,
                "lastModified": "2024-05-04T06:51:01.978484Z",
                "taxAmount": 0.0,
                "isForexGainLossLine": false,
                "openBalance": 0.0
              },
              {
                "homeAmount": 0.0,
                "deferred": false,
                "homeCostAmount": 0.0,
                "isModifiedInClosedPeriod": false,
                "detailType": "TAX",
                "specialTaxType": "NONE",
                "remainingAmount": 0.0,
                "customExtensionValues": [],
                "rate": {
                  "type": "PERCENTAGE",
                  "value": 6.25
                },
                "otherAccountId": "82",
                "customerId": "664",
                "inclusiveAmount": 0.0,
                "currency": {
                  "currencyType": "USD",
                  "exchangeRate": {
                    "type": "ABSOLUTE",
                    "value": 1.0
                  }
                },
                "id": "5",
                "taxRateId": 2,
                "subTotalAmount": 0.0,
                "amount": 0.0,
                "netAmount": 0.0,
                "costAmount": 0.0,
                "clearState": "NEEDS_TO_BE",
                "transactionId": "31645",
                "specialTaxOpenBalance": 0.0,
                "sequence": 5,
                "accountId": "261",
                "lineOrder": 5,
                "userEnteredAmount": 0.0,
                "userEnteredHomeAmount": 0.0,
                "isInventoryCostingLine": false,
                "taxOverrideDeltaAmount": 0.0,
                "lastModified": "2024-05-04T06:51:01.978484Z",
                "taxAmount": 0.0,
                "isForexGainLossLine": false,
                "openBalance": 0.0
              }
            ],
            "email": "apruitt742@example.com",
            "merchantAccountServiceInfo": {
              "amount": 0.0
            },
            "amount": 210.0,
            "deliveryInfo": {},
            "contactId": "664",
            "netAmount": 0.0,
            "approval": {},
            "active": true,
            "costAmount": 0.0,
            "nonPostingTransactionInfo": {},
            "version": 0,
            "accountReceivablePaidState": "NEEDS_TO_BE",
            "accountId": "82",
            "companyId": "0000000000",
            "customFieldValues": [],
            "exceptionFlag": false,
            "lastModified": "2024-05-04T06:51:01.978484Z",
            "indirectTaxInfo": {
              "taxAmount": 0.0
            }
          },
          "ADDITIONAL_INFO": "{\"firmId\":\"0000000001\",\"firmName\":\"Dana Kirkland\",\"rethink\":false,\"accountantName\":\"Dana Kirkland\"}",
          "AUDIT_ID": "99962355",
          "DOC_NUM": "1758",
          "CONTEXT_INFORMATION": "{\"intuitTid\":\"1-6635dad5-6c2ab5966872c46b55bbf58b\",\"locale\":\"US\",\"userAgent\":\"V3DotNetSDK4.0.0.0\",\"remoteAddress\":\"203.0.113.14\",\"span\":null,\"trace\":null,\"originalAssetId\":null,\"originalAssetAlias\":null,\"qboAuditEnabled\":true,\"language\":\"en\"}",
          "TX_NAME": "Aaron Pruitt",
          "ACTION_TYPE_ID": "3",
          "ELEMENTID": "31645",
          "TX_CURRENCY_TYPE": "1",
          "TX_DATE": "2017-06-20",
          "op_type": "I",
          "AUDIT_DATE_TIME": "2024-05-03 23:51:02",
          "APP_ASSET_ID": "3821321876121796053",
          "TX_ACCOUNT": "1100 Accounts Receivable",
          "LAST_MODIFIED_UTC": "2024-05-04 06:51:01.978000000",
          "COMPANY_ID": "0000000000"
        },
        "entityType": "audit_info",
        "eventType": "ADD",
        "extractedFields": {},
        "groupEventType": "",
        "id": "31645",
        "version": "2",
        "realmId": "0000000000",
        "intuitTid": "1-6635dad5-6c2ab5966872c46b55bbf58b",
        "isGroup": false,
        "idempotenceKey": "a5a61531-1735-4171-9f88-a68942693b21",
        "documentIsComplete": "true"
      },
      "when": {
        "createdDate": "2024-05-04T06:51:01.978Z",
        "updatedDate": "2024-05-04T06:51:01.978Z"
      },
      "where": {
        "deviceId": "",
        "ipAddress": "",
        "userAgent": ""
      },
      "who": {
        "userId": "1388896660",
        "accountant": "{\"firmId\":\"0000000001\",\"firmName\":\"Dana Kirkland\",\"accountantName\":\"Dana Kirkland\"}"
      }
    }
  ],
  "pageInfo": {
    "totalLogs": 3,
    "startIndex": 0,
    "size": 100
  }
}""".as[AuditRecords].value

  val auditRecordsWithBalanceIncrease: AuditRecords = parser.parse(Resources.r_1815_auditJson).value.as[AuditRecords].value

  val auditRecordR1961: AuditRecords = parser.parse(Resources.Customer845.r_1961_auditJson).value.as[AuditRecords].value

  val auditRecordR1870: AuditRecords = parser.parse(Resources.Customer845.r_1870_auditJson).value.as[AuditRecords].value

  val invoice39542: Invoice = parser.parse(Resources.Customer845.invoice39542Json).value.as[InvoiceResponse].value.Invoice

  val invoice39608: Invoice = parser.parse(Resources.Customer845.invoice39608Json).value.as[InvoiceResponse].value.Invoice

  //
  // val invoice41918: Invoice = parser.parse(Resources.Custome).value.as[InvoiceResponse].value.Invoice
}
