package com.jcube.quickbooks.services

import cats.effect.testing.scalatest.AsyncIOSpec
import com.github.tomakehurst.wiremock.WireMockServer
import com.github.tomakehurst.wiremock.client.WireMock
import com.github.tomakehurst.wiremock.core.WireMockConfiguration._
import com.jcube.quickbooks.model.Config
import org.scalatest.flatspec.AsyncFlatSpecLike
import org.scalatest.matchers.should.Matchers
import org.scalatest.{AsyncTestSuite, BeforeAndAfterAll, EitherValues, FutureOutcome}

trait AsyncUnitSpec extends AsyncFlatSpecLike with AsyncIOSpec with EitherValues with Matchers {
  lazy val config: Config = Config.load().value
}

trait WireMockSupport extends BeforeAndAfterAll {
  this: AsyncTestSuite =>

  val wireMockPort = 12345
  val wireMockServer = new WireMockServer(wireMockConfig().port(wireMockPort))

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



