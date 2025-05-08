package com.jcube.quickbooks.services

import cats.effect.testing.scalatest.AsyncIOSpec
import com.github.tomakehurst.wiremock.WireMockServer
import com.github.tomakehurst.wiremock.client.WireMock
import com.github.tomakehurst.wiremock.core.WireMockConfiguration._
import com.jcube.quickbooks.model.Config
import com.typesafe.config.ConfigFactory
import org.mockito.IdiomaticMockito
import org.scalatest.concurrent.ScalaFutures
import org.scalatest.flatspec.AsyncFlatSpecLike
import org.scalatest.matchers.should.Matchers
import org.scalatest.{AsyncTestSuite, BeforeAndAfterAll, BeforeAndAfterEach, EitherValues}

trait AsyncUnitSpec extends AsyncFlatSpecLike with AsyncIOSpec with EitherValues with Matchers with IdiomaticMockito

trait WireMockSupport extends BeforeAndAfterAll with EitherValues with ScalaFutures with BeforeAndAfterEach {
  this: AsyncTestSuite =>

  lazy val wireMockServer = new WireMockServer(wireMockConfig().dynamicPort())

  lazy val wiremockBaseUrl = s"http://localhost:${wireMockServer.port()}"
  def config: Config = {
    val cfg = ConfigFactory.parseString(
      s"""
         |wiremock.url = "$wiremockBaseUrl"
         |app {
         |  realmId = "0000000000"
         |  cookieFile = "cookie"
         |  authorization = "Intuit_APIKey intuit_apikey=REPLACE_WITH_YOUR_API_KEY, intuit_apikey_version=1.0"
         |  audit {
         |    batchSize = 50
         |    url = "$wiremockBaseUrl"
         |  }
         |  online {
         |    baseUrl = "$wiremockBaseUrl"
         |    itemUrl = "$wiremockBaseUrl/item"
         |    accountUrl = "$wiremockBaseUrl/account"
         |    invoiceUrl = "$wiremockBaseUrl/invoice"
         |    paymentUrl = "$wiremockBaseUrl/payment"
         |    batchUrl = "$wiremockBaseUrl/batch"
         |    queryUrl = "$wiremockBaseUrl/query"
         |    depositUrl = "$wiremockBaseUrl/deposit"
         |  }
         |  recoverDateRange {
         |    from = "2024-05-03T00:00:00.000Z"
         |    to = "2024-05-04T18:00:00.000Z"
         |  }
         |}
         |
         |""".stripMargin
    )

    Config.load(cfg).value
  }

  abstract override protected def beforeAll(): Unit = {
    super.beforeAll()
    wireMockServer.start()
    WireMock.configureFor("localhost", wireMockServer.port())
  }

  abstract override protected def afterAll(): Unit = {
    super.afterAll()
    wireMockServer.stop()
  }

  override protected def beforeEach(): Unit = {
    wireMockServer.resetAll()
    super.beforeEach()
  }

  override protected def afterEach(): Unit = {
    wireMockServer.resetAll()
    super.afterEach()
  }
}



