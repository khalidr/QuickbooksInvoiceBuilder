package com.jcube.quickbooks.model

import cats.implicits.toBifunctorOps
import com.jcube.quickbooks.model.Config.{Auth, Cookie}
import com.typesafe.config.ConfigFactory
import sttp.model.Uri

import scala.io.Source

case class Config(authorization: Auth, cookie: Cookie, auditUrl: Uri, itemUri: Uri, accountUri: Uri, invoiceUrl: Uri)

object Config {
  case class Auth(value: String) extends AnyVal
  case class Cookie(value: String) extends AnyVal

  def load(): Either[AppError, Config] = {
    val configFac = ConfigFactory.load()

    lazy val auth: Auth = Auth(configFac.getString("app.authorization"))
    lazy val cookie:Cookie = {
      val source = Source.fromResource(configFac.getString("app.cookieFile"))
      val cookie = Cookie(source.mkString)
      source.close()
      cookie
    }

    val errorOr = for {
      auditUrl <- Uri.parse( configFac.getString("app.auditUrl"))
      accountUrl <- Uri.parse(configFac.getString("app.online.accountUrl"))
      itemUrl <-  Uri.parse(configFac.getString("app.online.itemUrl"))
      invoiceUrl <- Uri.parse(configFac.getString("app.online.invoiceUrl"))
    } yield {
      Config(auth, cookie, auditUrl, itemUrl, accountUrl, invoiceUrl)
    }

    errorOr.leftMap(LoadError)
  }
}
