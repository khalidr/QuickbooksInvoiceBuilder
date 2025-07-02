package com.jcube.quickbooks.services

import cats.effect.IO
import com.github.tomakehurst.wiremock.client.WireMock
import com.github.tomakehurst.wiremock.client.WireMock.{containing, equalToJson, okJson, urlEqualTo}
import com.jcube.quickbooks.model.audit.AuditRequest.AuditRequestOffset.Zero
import com.jcube.quickbooks.model.audit.AuditRequest.EventType.DELETE
import com.jcube.quickbooks.model.audit.AuditRequest.{AuditRequestOffset, DateRange}
import com.jcube.quickbooks.model.audit.What.AuditId
import com.jcube.quickbooks.model.audit.{AuditRecords, AuditRequest, TransactionLineType, TransactionType}
import com.jcube.quickbooks.model.{Config, TaxCodeId}
import com.jcube.quickbooks.reporting.{InvoiceCsvLogger, LoadAuditRecords, ParseInvoiceCsv}
import com.jcube.quickbooks.services.AuditRecordServiceSpec.responseJson
import com.jcube.quickbooks.services.Resources.{deletedSingleAuditJson, singleAuditJson}
import io.circe.literal.JsonStringContext
import io.circe.syntax.EncoderOps
import org.scalatest.OptionValues.convertOptionToValuable

import java.nio.file.Paths
import java.time.ZonedDateTime

class AuditRecordServiceSpec extends AsyncUnitSpec with WireMockSupport {

  "AuditRecordService" should "successfully fetch auditRecords of a Deleted invoice" in {

    val dateRange = DateRange(ZonedDateTime.parse("2023-05-03T04:00:00.000Z"), ZonedDateTime.parse("2023-05-05T03:59:59.000Z"))

    val cfg = config.copy(dateRange = dateRange)

    wireMockServer.stubFor(
      WireMock.post(urlEqualTo("/"))
        .withRequestBody(equalToJson(AuditRequest.forRange(cfg, dateRange, AuditRequestOffset(0), DELETE).asJson.noSpaces))
        .willReturn(okJson(deletedSingleAuditJson)))

    wireMockServer.stubFor(
      WireMock.post(urlEqualTo("/"))
        .withRequestBody(containing("32371"))
        .willReturn(okJson(singleAuditJson)))
    val logger = mock[InvoiceCsvLogger[IO]]

    val service = AuditRecordService[IO](cfg, logger)

    {
      for {
        ids <- service.getDeletedRecordIds(offset = Zero)
        record <- service.getAuditRecord(ids.auditIds.head, dateRange.upperBound)
      } yield record
    }.asserting { maybeRecord =>
      maybeRecord.value.logs should not be empty
    }
  }

  it should "only fetch invoices" in {
    val dateRange = DateRange(ZonedDateTime.parse("2023-05-03T04:00:00.000Z"), ZonedDateTime.parse("2023-05-05T03:59:59.000Z"))

    val cfg = config.copy(dateRange = dateRange)

    wireMockServer.stubFor(
      WireMock.post(urlEqualTo("/"))
        .withRequestBody(equalToJson(AuditRequest.forRange(cfg, dateRange, AuditRequestOffset(0), DELETE).asJson.noSpaces))
        .willReturn(okJson(deletedSingleAuditJson)))

    wireMockServer.stubFor(
      WireMock.post(urlEqualTo("/"))
        .withRequestBody(containing("32371"))
        .willReturn(okJson(responseJson.noSpaces)))
    val logger = mock[InvoiceCsvLogger[IO]]

    val service = AuditRecordService[IO](cfg, logger)

    {
      for {
        ids <- service.getDeletedRecordIds(offset = Zero)
        record <- service.getAuditRecord(ids.auditIds.head, dateRange.upperBound)
      } yield record
    }.asserting { maybeRecord =>
      maybeRecord.value.logs.flatMap(_.what.entity.TRANSACTION.flatMap(_.`type`)).distinct should (be (List(TransactionType.INVOICE)) or be (empty))
    }
  }

  it should "fetch a real deleted invoice" ignore {
    val cfg = Config.load().value
    val logger = mock[InvoiceCsvLogger[IO]]

    AuditRecordService[IO](cfg, logger).getAuditRecord(AuditId("14828"), ZonedDateTime.now()).asserting { rec =>
      rec.value.logs.size shouldBe 6
    }
  }

  it should "parse an AuditLog response" in {
    val auditRecords = responseJson.as[AuditRecords].value
    auditRecords.pageInfo.totalLogs shouldBe 5

    println(auditRecords.asJson)
    succeed
  }

  it should "parse" in {

    val product: TransactionLineType = TransactionLineType.PRODUCT
    val taxCodeId = TaxCodeId("abc")

    //println(product.asJson(TransactionLineType.circeEncoder))

    println(taxCodeId.asJson)

    succeed

  }

  it should "load audit logs" in {
    val auditRecordsOrError = LoadAuditRecords(Paths.get("logs/auditlog_json.txt"))
    val invoicesOrError = ParseInvoiceCsv[IO](Paths.get("logs/run_december_4/invoices.both_runs_filtered.csv"))



    val rightValue = auditRecordsOrError.value
    val filtered = rightValue.filter(_.logs.size != 100)

    val records = filtered
      .flatMap(_.logs)
      .filter(_.what.entity.DOC_NUM.nonEmpty)
      .distinct // there are indeed duplicates
      .filterNot(_.what.eventType.contains(DELETE))
    val auditRecordsByAuditId = records
      .groupBy(_.what.id)

    for {
      reportLines <- invoicesOrError
      auditIds = reportLines.filter(_.success).map(_.auditId).distinct
      auditRecords = auditRecordsByAuditId.view.filterKeys(auditIds.contains).toMap
    } yield {
      val xx = records.count(xx => xx.what.entity.ELEMENTID.isEmpty) //0
      val withLinks = auditRecords.view.mapValues(_.flatMap(_.what.entity.TRANSACTION.flatMap(_.links))).filter(_._2.nonEmpty).toMap

      val creditMemo = auditRecords.flatMap(x => x._2.find(_.what.entity.TRANSACTION.exists(_.`type`.contains(TransactionType.Other("CREDIT_MEMO"))))) //CREDIT_MEMO
      val x = auditRecords.flatMap(_._2.flatMap(_.what.entity.TRANSACTION.flatMap(_.`type`))).toList.distinct //INVOICE, RECEIVED_PAYMENT, Other(CREDIT_MEMO)
      println(x.map(_.entryName).mkString(", "))
      auditRecords should not be empty
    }


//auditRecordsByAuditId.filter(_._2.filter(_.what.entity.TRANSACTION.l))
  }
}

object AuditRecordServiceSpec {
  val responseJson =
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
          "TX_AMOUNT": "300.0000000",
          "ADDITIONAL_INFO": "{\"firmId\":\"0000000001\",\"firmName\":\"Dana Kirkland\",\"rethink\":false,\"accountantName\":\"Dana Kirkland\"}",
          "AUDIT_ID": "99932673",
          "DOC_NUM": "2161",
          "CONTEXT_INFORMATION": "{\"intuitTid\":\"1-6635ced5-171b1e3d46a9f5c87b65dc3a\",\"locale\":\"US\",\"userAgent\":\"V3DotNetSDK4.0.0.0\",\"remoteAddress\":\"203.0.113.14\",\"span\":null,\"trace\":null,\"originalAssetId\":null,\"originalAssetAlias\":null,\"qboAuditEnabled\":true,\"language\":\"en\"}",
          "TX_NAME": "Sunbright",
          "ACTION_TYPE_ID": "5",
          "ELEMENTID": "9764",
          "TX_CURRENCY_TYPE": "1",
          "TX_DATE": "2019-01-11",
          "op_type": "I",
          "AUDIT_DATE_TIME": "2024-05-03 22:59:50",
          "APP_ASSET_ID": "3821321876121796053",
          "TX_ACCOUNT": "1100 Accounts Receivable",
          "LAST_MODIFIED_UTC": "2024-05-04 05:59:49.759000000",
          "COMPANY_ID": "0000000000"
        },
        "entityType": "audit_info",
        "eventType": "DELETE",
        "extractedFields": {},
        "groupEventType": "",
        "id": "9764",
        "version": "2",
        "realmId": "0000000000",
        "intuitTid": "1-6635ced5-171b1e3d46a9f5c87b65dc3a",
        "isGroup": false,
        "idempotenceKey": "25_audit_0eb6ad6d388ce8705344a794ddd3742f",
        "documentIsComplete": "true"
      },
      "when": {
        "createdDate": "2024-05-04T05:59:49.759Z",
        "updatedDate": "2024-05-04T05:59:49.759Z"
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
          "ELEMENTID": "9764",
          "TRANSACTION": {
            "date": "2019-01-11",
            "homeAmount": 300,
            "metadata": {
              "createdByUserId": "1388881510",
              "created": "2019-01-11T17:34:34Z",
              "modifiedByAppId": "System",
              "modified": "2019-01-11T17:43:30Z",
              "createdByAppId": "System",
              "modifiedByUserId": "1388881510"
            },
            "addresses": [],
            "customFields": [],
            "tagIds": [],
            "shippingInfo": {},
            "dueDate": "2019-01-11",
            "externalTransactionReferences": [],
            "type": "INVOICE",
            "isModifiedInClosedPeriod": false,
            "balance": 0,
            "referenceNumber": "2161",
            "purchaseOrderInfo": {},
            "journalEntryInfo": {
              "isAdjusting": false
            },
            "currency": {
              "currencyType": "USD",
              "exchangeRate": {
                "type": "ABSOLUTE",
                "value": 1
              }
            },
            "estimateInfo": {},
            "voided": false,
            "id": "9764",
            "sourceEntityVersion": 3,
            "lines": [
              {
                "homeAmount": 300,
                "deferred": false,
                "amount": 300,
                "netAmount": 0,
                "isModifiedInClosedPeriod": false,
                "accountReceivablePaidState": "HAS_BEEN",
                "sequence": 0,
                "accountId": "82",
                "lineOrder": 0,
                "referenceNumber": "2161",
                "otherAccountId": "284",
                "userEnteredAmount": 300,
                "userEnteredHomeAmount": 300,
                "customerId": "815",
                "isInventoryCostingLine": false,
                "currency": {
                  "currencyType": "USD",
                  "exchangeRate": {
                    "type": "ABSOLUTE",
                    "value": 1
                  }
                },
                "taxAmount": 0,
                "isForexGainLossLine": false,
                "openBalance": 0
              },
              {
                "homeAmount": -300,
                "deferred": false,
                "amount": -300,
                "quantity": 20,
                "productId": "381",
                "serviceDate": "2019-01-11",
                "netAmount": 0,
                "description": "3D Content - Jan 7-11",
                "type": "PRODUCT",
                "isModifiedInClosedPeriod": false,
                "sequence": 1,
                "accountId": "284",
                "lineOrder": 1,
                "rate": {
                  "type": "ABSOLUTE",
                  "value": 15
                },
                "otherAccountId": "82",
                "userEnteredAmount": 300,
                "userEnteredHomeAmount": 300,
                "customerId": "815",
                "isInventoryCostingLine": false,
                "currency": {
                  "currencyType": "USD",
                  "exchangeRate": {
                    "type": "ABSOLUTE",
                    "value": 1
                  }
                },
                "taxAmount": 0,
                "isForexGainLossLine": false,
                "openBalance": 0
              }
            ],
            "merchantAccountServiceInfo": {
              "amount": 0
            },
            "amount": 300,
            "deliveryInfo": {
              "deliveryType": "PRINT"
            },
            "contactId": "815",
            "active": true,
            "nonPostingTransactionInfo": {},
            "version": 3,
            "accountReceivablePaidState": "HAS_BEEN",
            "accountId": "82",
            "companyId": "0000000000",
            "salesPrintState": "HAS_BEEN",
            "customFieldValues": []
          },
          "AUDIT_DATE_TIME": "2019-01-11 09:43:30",
          "AUDIT_ID": "0000000000-9764-0-0-1547228610",
          "op_ts": "2019-01-11 09:43:30.000000",
          "LAST_MODIFIED_UTC": "2019-01-11 17:43:30.000000000",
          "COMPANY_ID": "0000000000"
        },
        "entityType": "audit_info_system",
        "extractedFields": {},
        "groupEventType": "",
        "id": "9764",
        "version": "",
        "realmId": "0000000000",
        "intuitTid": "",
        "isGroup": false,
        "idempotenceKey": "audittxn_historic_0000000000_9764_0_1705014393516",
        "documentIsComplete": "true"
      },
      "when": {
        "createdDate": "2019-01-11T17:43:30.000Z",
        "updatedDate": "2019-01-11T17:43:30.000Z"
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
          "AGENT_ID": "1388877265",
          "TX_TYPE_ID": "4",
          "LIST_TYPE_ID": "7",
          "USER_ID": "1388881510",
          "TX_AMOUNT": "300.0000000",
          "TRANSACTION": {
            "date": "2019-01-11",
            "homeAmount": 300,
            "metadata": {
              "auditId": "2500000002986852070",
              "createdByUserId": "1388881510",
              "auditDateTime": "2019-01-11T09:36:10",
              "created": "2019-01-11T17:34:34Z",
              "modifiedByAppId": "5837808609172952360",
              "modified": "2019-01-11T17:36:10Z",
              "createdByAppId": "5837808609172952360",
              "modifiedByUserId": "1388881510"
            },
            "addresses": [],
            "customFields": [],
            "tagIds": [],
            "shippingInfo": {},
            "dueDate": "2019-01-11",
            "externalTransactionReferences": [],
            "type": "INVOICE",
            "isModifiedInClosedPeriod": false,
            "balance": 300,
            "referenceNumber": "2161",
            "purchaseOrderInfo": {},
            "journalEntryInfo": {
              "isAdjusting": false
            },
            "currency": {
              "currencyType": "USD",
              "exchangeRate": {
                "type": "ABSOLUTE",
                "value": 1
              }
            },
            "estimateInfo": {},
            "voided": false,
            "id": "9764",
            "sourceEntityVersion": 3,
            "lines": [
              {
                "homeAmount": 300,
                "deferred": false,
                "amount": 300,
                "netAmount": 0,
                "isModifiedInClosedPeriod": false,
                "accountReceivablePaidState": "NEEDS_TO_BE",
                "sequence": 0,
                "accountId": "82",
                "lineOrder": 0,
                "referenceNumber": "2161",
                "otherAccountId": "284",
                "userEnteredAmount": 300,
                "userEnteredHomeAmount": 300,
                "customerId": "815",
                "isInventoryCostingLine": false,
                "currency": {
                  "currencyType": "USD",
                  "exchangeRate": {
                    "type": "ABSOLUTE",
                    "value": 1
                  }
                },
                "taxAmount": 0,
                "isForexGainLossLine": false,
                "openBalance": 300
              },
              {
                "homeAmount": -300,
                "deferred": false,
                "amount": -300,
                "quantity": 20,
                "productId": "381",
                "serviceDate": "2019-01-11",
                "netAmount": 0,
                "description": "3D Content - Jan 7-11",
                "type": "PRODUCT",
                "isModifiedInClosedPeriod": false,
                "sequence": 1,
                "accountId": "284",
                "lineOrder": 1,
                "rate": {
                  "type": "ABSOLUTE",
                  "value": 15
                },
                "otherAccountId": "82",
                "userEnteredAmount": 300,
                "userEnteredHomeAmount": 300,
                "customerId": "815",
                "isInventoryCostingLine": false,
                "currency": {
                  "currencyType": "USD",
                  "exchangeRate": {
                    "type": "ABSOLUTE",
                    "value": 1
                  }
                },
                "taxAmount": 0,
                "isForexGainLossLine": false,
                "openBalance": 0
              }
            ],
            "merchantAccountServiceInfo": {
              "amount": 0
            },
            "amount": 300,
            "deliveryInfo": {
              "deliveryType": "PRINT"
            },
            "contactId": "815",
            "active": true,
            "nonPostingTransactionInfo": {},
            "version": 2,
            "accountReceivablePaidState": "NEEDS_TO_BE",
            "accountId": "82",
            "companyId": "0000000000",
            "salesPrintState": "HAS_BEEN",
            "customFieldValues": []
          },
          "AUDIT_ID": "2500000002986852070",
          "DOC_NUM": "2161",
          "op_ts": "2019-01-11 09:36:10.000000",
          "TX_NAME": "Sunbright",
          "ACTION_TYPE_ID": "4",
          "ELEMENTID": "9764",
          "TX_CURRENCY_TYPE": "1",
          "TX_DATE": "2019-01-11 00:00:00",
          "AUDIT_DATE_TIME": "2019-01-11 09:36:10",
          "APP_ASSET_ID": "5837808609172952360",
          "TX_ACCOUNT": "1100 Accounts Receivable",
          "COMPANY_ID": "0000000000"
        },
        "entityType": "audit_info",
        "eventType": "EDIT",
        "extractedFields": {},
        "groupEventType": "",
        "id": "9764",
        "version": "2",
        "realmId": "0000000000",
        "intuitTid": "",
        "isGroup": false,
        "idempotenceKey": "audittxn_historic_0000000000_9764_0_1705014393516",
        "documentIsComplete": "true"
      },
      "when": {
        "createdDate": "2019-01-11T17:36:10.000Z",
        "updatedDate": "2019-01-11T17:36:10.000Z"
      },
      "where": {
        "deviceId": "",
        "ipAddress": "",
        "userAgent": ""
      },
      "who": {
        "userId": "1388881510",
        "accountant": "{}"
      }
    },
    {
      "what": {
        "defaultEventDescription": "",
        "entity": {
          "AGENT_ID": "1388877265",
          "TX_TYPE_ID": "4",
          "LIST_TYPE_ID": "7",
          "USER_ID": "1388881510",
          "TX_AMOUNT": "300.0000000",
          "TRANSACTION": {
            "date": "2019-01-11",
            "homeAmount": 300,
            "metadata": {
              "auditId": "2500000002986849703",
              "createdByUserId": "1388881510",
              "auditDateTime": "2019-01-11T09:34:37",
              "created": "2019-01-11T17:34:34Z",
              "modifiedByAppId": "5837808609172952360",
              "modified": "2019-01-11T17:34:37Z",
              "createdByAppId": "5837808609172952360",
              "modifiedByUserId": "1388881510"
            },
            "addresses": [],
            "customFields": [],
            "tagIds": [],
            "shippingInfo": {},
            "dueDate": "2019-01-11",
            "externalTransactionReferences": [],
            "type": "INVOICE",
            "isModifiedInClosedPeriod": false,
            "balance": 300,
            "referenceNumber": "2161",
            "purchaseOrderInfo": {},
            "journalEntryInfo": {
              "isAdjusting": false
            },
            "currency": {
              "currencyType": "USD",
              "exchangeRate": {
                "type": "ABSOLUTE",
                "value": 1
              }
            },
            "estimateInfo": {},
            "voided": false,
            "id": "9764",
            "sourceEntityVersion": 3,
            "lines": [
              {
                "homeAmount": 300,
                "deferred": false,
                "amount": 300,
                "netAmount": 0,
                "isModifiedInClosedPeriod": false,
                "accountReceivablePaidState": "NEEDS_TO_BE",
                "sequence": 0,
                "accountId": "82",
                "lineOrder": 0,
                "referenceNumber": "2161",
                "otherAccountId": "284",
                "userEnteredAmount": 300,
                "userEnteredHomeAmount": 300,
                "customerId": "815",
                "isInventoryCostingLine": false,
                "currency": {
                  "currencyType": "USD",
                  "exchangeRate": {
                    "type": "ABSOLUTE",
                    "value": 1
                  }
                },
                "taxAmount": 0,
                "isForexGainLossLine": false,
                "openBalance": 300
              },
              {
                "homeAmount": -300,
                "deferred": false,
                "amount": -300,
                "quantity": 20,
                "productId": "381",
                "serviceDate": "2019-01-11",
                "netAmount": 0,
                "description": "3D Content - Jan 7-11",
                "type": "PRODUCT",
                "isModifiedInClosedPeriod": false,
                "sequence": 1,
                "accountId": "284",
                "lineOrder": 1,
                "rate": {
                  "type": "ABSOLUTE",
                  "value": 15
                },
                "otherAccountId": "82",
                "userEnteredAmount": 300,
                "userEnteredHomeAmount": 300,
                "customerId": "815",
                "isInventoryCostingLine": false,
                "currency": {
                  "currencyType": "USD",
                  "exchangeRate": {
                    "type": "ABSOLUTE",
                    "value": 1
                  }
                },
                "taxAmount": 0,
                "isForexGainLossLine": false,
                "openBalance": 0
              }
            ],
            "merchantAccountServiceInfo": {
              "amount": 0
            },
            "amount": 300,
            "deliveryInfo": {
              "deliveryType": "PRINT"
            },
            "contactId": "815",
            "active": true,
            "nonPostingTransactionInfo": {},
            "version": 1,
            "accountReceivablePaidState": "NEEDS_TO_BE",
            "accountId": "82",
            "companyId": "0000000000",
            "salesPrintState": "HAS_BEEN",
            "customFieldValues": []
          },
          "AUDIT_ID": "2500000002986849703",
          "DOC_NUM": "2161",
          "op_ts": "2019-01-11 09:34:37.000000",
          "TX_NAME": "Sunbright",
          "ACTION_TYPE_ID": "4",
          "ELEMENTID": "9764",
          "TX_CURRENCY_TYPE": "1",
          "TX_DATE": "2019-01-11 00:00:00",
          "AUDIT_DATE_TIME": "2019-01-11 09:34:37",
          "APP_ASSET_ID": "5837808609172952360",
          "TX_ACCOUNT": "1100 Accounts Receivable",
          "COMPANY_ID": "0000000000"
        },
        "entityType": "audit_info",
        "eventType": "EDIT",
        "extractedFields": {},
        "groupEventType": "",
        "id": "9764",
        "version": "2",
        "realmId": "0000000000",
        "intuitTid": "",
        "isGroup": false,
        "idempotenceKey": "audittxn_historic_0000000000_9764_0_1705014393516",
        "documentIsComplete": "true"
      },
      "when": {
        "createdDate": "2019-01-11T17:34:37.000Z",
        "updatedDate": "2019-01-11T17:34:37.000Z"
      },
      "where": {
        "deviceId": "",
        "ipAddress": "",
        "userAgent": ""
      },
      "who": {
        "userId": "1388881510",
        "accountant": "{}"
      }
    },
    {
      "what": {
        "defaultEventDescription": "",
        "entity": {
          "AGENT_ID": "1388877265",
          "TX_TYPE_ID": "4",
          "LIST_TYPE_ID": "7",
          "USER_ID": "1388881510",
          "TX_AMOUNT": "300.0000000",
          "TRANSACTION": {
            "date": "2019-01-11",
            "homeAmount": 300,
            "metadata": {
              "auditId": "2500000002986849623",
              "createdByUserId": "1388881510",
              "auditDateTime": "2019-01-11T09:34:34",
              "created": "2019-01-11T17:34:34Z",
              "modifiedByAppId": "5837808609172952360",
              "modified": "2019-01-11T17:34:34Z",
              "createdByAppId": "5837808609172952360",
              "modifiedByUserId": "1388881510"
            },
            "addresses": [],
            "customFields": [],
            "tagIds": [],
            "shippingInfo": {},
            "dueDate": "2019-01-11",
            "externalTransactionReferences": [],
            "type": "INVOICE",
            "isModifiedInClosedPeriod": false,
            "balance": 300,
            "referenceNumber": "2161",
            "purchaseOrderInfo": {},
            "journalEntryInfo": {
              "isAdjusting": false
            },
            "currency": {
              "currencyType": "USD",
              "exchangeRate": {
                "type": "ABSOLUTE",
                "value": 1
              }
            },
            "estimateInfo": {},
            "voided": false,
            "id": "9764",
            "sourceEntityVersion": 3,
            "lines": [
              {
                "homeAmount": 300,
                "deferred": false,
                "amount": 300,
                "netAmount": 0,
                "isModifiedInClosedPeriod": false,
                "accountReceivablePaidState": "NEEDS_TO_BE",
                "sequence": 0,
                "accountId": "82",
                "lineOrder": 0,
                "referenceNumber": "2161",
                "otherAccountId": "284",
                "userEnteredAmount": 300,
                "userEnteredHomeAmount": 300,
                "customerId": "815",
                "isInventoryCostingLine": false,
                "currency": {
                  "currencyType": "USD",
                  "exchangeRate": {
                    "type": "ABSOLUTE",
                    "value": 1
                  }
                },
                "taxAmount": 0,
                "isForexGainLossLine": false,
                "openBalance": 300
              },
              {
                "homeAmount": -300,
                "deferred": false,
                "amount": -300,
                "quantity": 20,
                "productId": "381",
                "serviceDate": "2019-01-11",
                "netAmount": 0,
                "description": "3D Content - Jan 7-11",
                "type": "PRODUCT",
                "isModifiedInClosedPeriod": false,
                "sequence": 1,
                "accountId": "284",
                "lineOrder": 1,
                "rate": {
                  "type": "ABSOLUTE",
                  "value": 15
                },
                "otherAccountId": "82",
                "userEnteredAmount": 300,
                "userEnteredHomeAmount": 300,
                "customerId": "815",
                "isInventoryCostingLine": false,
                "currency": {
                  "currencyType": "USD",
                  "exchangeRate": {
                    "type": "ABSOLUTE",
                    "value": 1
                  }
                },
                "taxAmount": 0,
                "isForexGainLossLine": false,
                "openBalance": 0
              }
            ],
            "merchantAccountServiceInfo": {
              "amount": 0
            },
            "amount": 300,
            "deliveryInfo": {
              "deliveryType": "PRINT"
            },
            "contactId": "815",
            "active": true,
            "nonPostingTransactionInfo": {},
            "version": 0,
            "accountReceivablePaidState": "NEEDS_TO_BE",
            "accountId": "82",
            "companyId": "0000000000",
            "salesPrintState": "NEEDS_TO_BE",
            "customFieldValues": []
          },
          "AUDIT_ID": "2500000002986849623",
          "DOC_NUM": "2161",
          "op_ts": "2019-01-11 09:34:34.000000",
          "TX_NAME": "Sunbright",
          "ACTION_TYPE_ID": "3",
          "ELEMENTID": "9764",
          "TX_CURRENCY_TYPE": "1",
          "TX_DATE": "2019-01-11 00:00:00",
          "AUDIT_DATE_TIME": "2019-01-11 09:34:34",
          "APP_ASSET_ID": "5837808609172952360",
          "TX_ACCOUNT": "1100 Accounts Receivable",
          "COMPANY_ID": "0000000000"
        },
        "entityType": "audit_info",
        "eventType": "ADD",
        "extractedFields": {},
        "groupEventType": "",
        "id": "9764",
        "version": "2",
        "realmId": "0000000000",
        "intuitTid": "",
        "isGroup": false,
        "idempotenceKey": "audittxn_historic_0000000000_9764_0_1705014393516",
        "documentIsComplete": "true"
      },
      "when": {
        "createdDate": "2019-01-11T17:34:34.000Z",
        "updatedDate": "2019-01-11T17:34:34.000Z"
      },
      "where": {
        "deviceId": "",
        "ipAddress": "",
        "userAgent": ""
      },
      "who": {
        "userId": "1388881510",
        "accountant": "{}"
      }
    },
    {
            "what": {
                "defaultEventDescription": "",
                "entity": {
                    "AGENT_ID": "1332518575",
                    "TX_TYPE_ID": "7",
                    "LIST_TYPE_ID": "7",
                    "USER_ID": "1388896660",
                    "TX_AMOUNT": "0E-7",
                    "TRANSACTION": {
                        "date": "2024-04-12",
                        "homeAmount": 0.0,
                        "homeCostAmount": 0.0,
                        "metadata": {
                            "auditId": "14293481",
                            "createdByUserId": "1388896660",
                            "monolithTransactionChunked": false,
                            "auditDateTime": "2024-04-12T17:01:28",
                            "created": "2024-04-13T00:01:28.552Z",
                            "modifiedByAppId": "3821321876121796053",
                            "modified": "2024-04-13T00:01:28.552Z",
                            "clusterId": 25,
                            "createdByAppId": "3821321876121796053",
                            "modifiedByUserId": "1388896660",
                            "csn": "92551791"
                        },
                        "addresses": [],
                        "customFields": [],
                        "tagIds": [],
                        "shippingInfo": {},
                        "externalTransactionReferences": [],
                        "type": "RECEIVED_PAYMENT",
                        "isModifiedInClosedPeriod": false,
                        "balance": 0.0,
                        "referenceNumber": "1427757723",
                        "paymentMethodId": "21",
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
                                    "amount": 180.0,
                                    "linkId": "1315243",
                                    "linkType": "AR",
                                    "id": "1315243-CHARGE",
                                    "transactionId": "26350",
                                    "transactionSequence": 0,
                                    "createDateTime": "2024-04-12T17:01:28",
                                    "sourceColumn": "CHARGE"
                                },
                                {
                                    "amount": 180.0,
                                    "linkId": "1315243",
                                    "linkType": "AR",
                                    "id": "1315243-CREDIT",
                                    "transactionId": "26346",
                                    "transactionSequence": 0,
                                    "createDateTime": "2024-04-12T17:01:28",
                                    "sourceColumn": "CREDIT"
                                }
                            ],
                            "headerLinks": []
                        },
                        "id": "26351",
                        "sourceEntityVersion": 0,
                        "lines": [
                            {
                                "homeAmount": 0.0,
                                "deferred": false,
                                "homeCostAmount": 0.0,
                                "isModifiedInClosedPeriod": false,
                                "remainingAmount": 0.0,
                                "customExtensionValues": [],
                                "referenceNumber": "1427757723",
                                "paymentMethodId": "21",
                                "otherAccountId": "82",
                                "customerId": "1833",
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
                                "amount": 0.0,
                                "netAmount": 0.0,
                                "costAmount": 0.0,
                                "transactionId": "26351",
                                "specialTaxOpenBalance": 0.0,
                                "sequence": 0,
                                "lineOrder": 0,
                                "userEnteredAmount": 0.0,
                                "userEnteredHomeAmount": 0.0,
                                "isInventoryCostingLine": false,
                                "taxOverrideDeltaAmount": 0.0,
                                "lastModified": "2024-04-13T00:01:28.08932Z",
                                "taxAmount": 0.0,
                                "isForexGainLossLine": false,
                                "openBalance": 0.0
                            },
                            {
                                "homeAmount": 0.0,
                                "deferred": false,
                                "homeCostAmount": 0.0,
                                "isModifiedInClosedPeriod": false,
                                "remainingAmount": 0.0,
                                "customExtensionValues": [],
                                "paidDate": "2024-04-12",
                                "paymentMethodId": "21",
                                "customerId": "1833",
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
                                "amount": 0.0,
                                "netAmount": 0.0,
                                "costAmount": 0.0,
                                "accountReceivablePaidState": "HAS_BEEN",
                                "transactionId": "26351",
                                "specialTaxOpenBalance": 0.0,
                                "sequence": 1,
                                "accountId": "82",
                                "lineOrder": 1,
                                "isInventoryCostingLine": false,
                                "taxOverrideDeltaAmount": 0.0,
                                "lastModified": "2024-04-13T00:01:28.08932Z",
                                "taxAmount": 0.0,
                                "isForexGainLossLine": false,
                                "openBalance": 0.0
                            }
                        ],
                        "merchantAccountServiceInfo": {
                            "amount": 0.0
                        },
                        "amount": 0.0,
                        "deliveryInfo": {},
                        "contactId": "1833",
                        "netAmount": 0.0,
                        "approval": {},
                        "active": true,
                        "costAmount": 0.0,
                        "nonPostingTransactionInfo": {},
                        "version": 0,
                        "accountReceivablePaidState": "HAS_BEEN",
                        "companyId": "0000000000",
                        "customFieldValues": [],
                        "exceptionFlag": false,
                        "lastModified": "2024-04-13T00:01:28.08932Z",
                        "indirectTaxInfo": {
                            "taxAmount": 0.0
                        }
                    },
                    "ADDITIONAL_INFO": "{\"firmId\":\"0000000001\",\"firmName\":\"Dana Kirkland\",\"rethink\":false,\"accountantName\":\"Dana Kirkland\"}",
                    "AUDIT_ID": "14293481",
                    "DOC_NUM": "1427757723",
                    "CONTEXT_INFORMATION": "{\"intuitTid\":\"1-6619cb57-500baedf2090c02859cfbe8a\",\"locale\":\"US\",\"userAgent\":\"V3DotNetSDK4.0.0.0\",\"remoteAddress\":\"203.0.113.14\",\"span\":null,\"trace\":null,\"originalAssetId\":null,\"originalAssetAlias\":null,\"qboAuditEnabled\":true,\"language\":\"en\"}",
                    "TX_NAME": "Elena Vargas",
                    "ACTION_TYPE_ID": "3",
                    "ELEMENTID": "26351",
                    "TX_CURRENCY_TYPE": "1",
                    "TX_DATE": "2024-04-12",
                    "op_type": "I",
                    "AUDIT_DATE_TIME": "2024-04-12 17:01:28",
                    "APP_ASSET_ID": "3821321876121796053",
                    "LAST_MODIFIED_UTC": "2024-04-13 00:01:28.089000000",
                    "COMPANY_ID": "0000000000"
                },
                "entityType": "audit_info",
                "eventType": "ADD",
                "extractedFields": {},
                "groupEventType": "",
                "id": "26351",
                "version": "2",
                "realmId": "0000000000",
                "intuitTid": "1-6619cb57-500baedf2090c02859cfbe8a",
                "isGroup": false,
                "idempotenceKey": "ef5192e1-2b63-4755-b18e-1d05d365918a",
                "documentIsComplete": "true",
                "snapshotVersion": ""
            },
            "when": {
                "createdDate": "2024-04-13T00:01:28.089Z",
                "updatedDate": "2024-04-13T00:01:28.089Z"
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
    "totalLogs": 5,
    "startIndex": 0,
    "size": 50
  }
}
          """
}
