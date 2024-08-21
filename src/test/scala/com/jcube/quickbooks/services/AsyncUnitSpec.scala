package com.jcube.quickbooks.services

import cats.effect.testing.scalatest.AsyncIOSpec
import com.github.tomakehurst.wiremock.WireMockServer
import com.github.tomakehurst.wiremock.client.WireMock
import com.github.tomakehurst.wiremock.core.WireMockConfiguration._
import com.jcube.quickbooks.model.Config
import com.typesafe.config.{ConfigFactory, ConfigValueFactory}
import org.mockito.IdiomaticMockito
import org.scalatest.flatspec.AsyncFlatSpecLike
import org.scalatest.matchers.should.Matchers
import org.scalatest.{AsyncTestSuite, BeforeAndAfterAll, EitherValues}

trait AsyncUnitSpec extends AsyncFlatSpecLike with AsyncIOSpec with EitherValues with Matchers with IdiomaticMockito

trait WireMockSupport extends BeforeAndAfterAll with EitherValues {
  this: AsyncTestSuite =>

  lazy val wireMockServer = new WireMockServer(wireMockConfig().dynamicPort())

  def config: Config = {
    val url = s"http://localhost:${wireMockServer.port()}"
    val cfg = ConfigFactory.parseString(
      s"""
         |wiremock.url = "$url"
         |app {
         |  realmId = "0000000000"
         |  cookieFile = "cookie"
         |  authorization = "Intuit_APIKey intuit_apikey=REPLACE_WITH_YOUR_API_KEY, intuit_apikey_version=1.0"
         |  audit {
         |    batchSize = 50
         |    url = "$url"
         |  }
         |  online {
         |    baseUrl = "$url"
         |    itemUrl = "$url/item"
         |    accountUrl = "$url/account"
         |    invoiceUrl = "$url/invoice"
         |    paymentUrl = "$url/payment"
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

  /*  override def withFixture(test: NoArgAsyncTest): FutureOutcome = {
      wireMockServer.resetAll()
      this.withFixture(test)
    }*/
}



