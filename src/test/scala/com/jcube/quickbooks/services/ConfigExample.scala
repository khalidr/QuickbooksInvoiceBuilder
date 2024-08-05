package com.jcube.quickbooks.services

import com.typesafe.config.{Config, ConfigFactory, ConfigValueFactory}
import org.scalatest.flatspec.AnyFlatSpec

class ConfigExampleSpec extends AnyFlatSpec {
  // Load the existing application.conf

  // Programmatically set the wiremock.url value
  val wiremockUrl = "http://localhost:8080"

  // Create a configuration with the new wiremock.url
  val wiremockConfig: Config = ConfigFactory.empty()
    .withValue("app.online.baseUrl", ConfigValueFactory.fromAnyRef(wiremockUrl))

  // Combine configurations using withFallback
  val combinedConfig: Config = wiremockConfig.withFallback(ConfigFactory.load("application.conf"))

  // Accessing the configuration values
  println(s"Cookie File: ${combinedConfig.getString("app.cookieFile")}")
  println(s"Realm ID: ${combinedConfig.getString("app.realmId")}")
  println(s"Authorization: ${combinedConfig.getString("app.authorization")}")
  println(s"Audit URL: ${combinedConfig.getString("app.audit.url")}")
  println(s"Online Base URL: ${combinedConfig.getString("app.online.baseUrl")}")
  println(s"Item URL: ${combinedConfig.getString("app.online.itemUrl")}")
  println(s"Account URL: ${combinedConfig.getString("app.online.accountUrl")}")
  println(s"Invoice URL: ${combinedConfig.getString("app.online.invoiceUrl")}")
  println(s"Payment URL: ${combinedConfig.getString("app.online.paymentUrl")}")

  it should "work" in { succeed}
}
