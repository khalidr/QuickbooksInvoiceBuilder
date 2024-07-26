package com.jcube.quickbooks.model

import cats.syntax.either._
import com.jcube.quickbooks.model.Config.{Auth, BatchSize, Cookie, RealmId}
import com.typesafe.config.ConfigFactory
import io.estatico.newtype.macros.newtype
import sttp.model.Uri

import scala.io.Source

case class Config(realmId: RealmId,
                  authorization: Auth,
                  cookie: Cookie,
                  auditUrl: Uri,
                  itemUri: Uri,
                  accountUri: Uri,
                  invoiceUrl: Uri,
                  paymentUrl: Uri,
                  batchSize: BatchSize)

object Config {
  @newtype case class Auth(value: String)

  @newtype case class Cookie(value: String)

  @newtype case class RealmId(value: String)

  @newtype case class BatchSize(value: Int)

  def load(): Either[AppError, Config] = {
    val configFac = ConfigFactory.load()

    lazy val auth: Auth = Auth(configFac.getString("app.authorization"))
    lazy val cookie: Cookie = {
      val source = Source.fromResource(configFac.getString("app.cookieFile"))
      val cookie = Cookie(source.mkString)
      source.close()
      cookie
    }

    val errorOr = for {
      realm <- Either.catchNonFatal(configFac.getString("app.realmId")).leftMap(_.getMessage)
      auditUrl <- Uri.parse(configFac.getString("app.audit.url"))
      accountUrl <- Uri.parse(configFac.getString("app.online.accountUrl"))
      itemUrl <- Uri.parse(configFac.getString("app.online.itemUrl"))
      invoiceUrl <- Uri.parse(configFac.getString("app.online.invoiceUrl"))
      paymentUrl <- Uri.parse(configFac.getString("app.online.paymentUrl"))
      batchSize <- Either.catchNonFatal(configFac.getInt("app.audit.batchSize")).leftMap(_.getMessage)
    } yield {
      Config(RealmId(realm), auth, cookie, auditUrl, itemUrl, accountUrl, invoiceUrl, paymentUrl, BatchSize(batchSize))
    }

    errorOr.leftMap(LoadError)
  }
}
