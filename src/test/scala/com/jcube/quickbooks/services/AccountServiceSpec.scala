package com.jcube.quickbooks.services

import cats.effect.IO
import com.github.tomakehurst.wiremock.client.WireMock
import com.github.tomakehurst.wiremock.client.WireMock.{okJson, urlPathEqualTo}
import com.jcube.quickbooks.model.Account.AccountId
import com.jcube.quickbooks.model.AccountResponse
import io.circe.generic.auto.{exportDecoder, exportEncoder}
import io.circe.syntax.EncoderOps
import org.scalacheck.Arbitrary
import org.scalacheck.ScalacheckShapeless.derivedArbitrary
import org.scalatest.OptionValues.convertOptionToValuable

class AccountServiceSpec extends AsyncUnitSpec with WireMockSupport {

  "AccountService" should "fetch an account" in {
    val accountId = AccountId("358")
    val path = config.accountUri.addPath(accountId.value).pathSegments.toString
    lazy val accountService: AccountService[IO] = AccountService[IO](config)
    val response = Arbitrary.arbitrary[AccountResponse].sample.value
    wireMockServer.stubFor(
      WireMock.get(urlPathEqualTo(path))
        .willReturn(okJson(response.asJson.noSpaces)))

    accountService.get(accountId).asserting {
      _.Account shouldBe response.Account
    }
  }
}
