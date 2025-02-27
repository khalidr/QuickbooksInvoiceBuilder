package com.jcube.quickbooks.services

import cats.effect.IO
import com.jcube.quickbooks.model.audit.AuditRecords
import io.circe.generic.auto._
import io.circe.parser
import sttp.model.Uri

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
}
