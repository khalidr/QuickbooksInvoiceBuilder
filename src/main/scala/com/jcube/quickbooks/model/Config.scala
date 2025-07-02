package com.jcube.quickbooks.model

import cats.syntax.either._
import com.jcube.quickbooks.model.Config.{Auth, BatchSize, Cookie, RealmId}
import com.jcube.quickbooks.model.audit.AuditRequest.DateRange
import com.typesafe.config.{ConfigFactory, Config => TypeSafeConfig}
import io.estatico.newtype.macros.newtype
import sttp.model.Uri

import java.time.ZonedDateTime
import scala.io.Source

case class Config(realmId: RealmId,
                  authorization: Auth,
                  cookie: Cookie,
                  baseUrl: Uri,
                  auditUrl: Uri,
                  itemUri: Uri,
                  accountUri: Uri,
                  invoiceUrl: Uri,
                  paymentUrl: Uri,
                  batchItemUrl: Uri,
                  queryUrl: Uri,
                  depositUrl: Uri,
                  batchSize: BatchSize,
                  dateRange: DateRange)

object Config {
  @newtype case class Auth(value: String)

  @newtype case class Cookie(value: String)

  @newtype case class RealmId(value: String)

  @newtype case class BatchSize(value: Int)

  def load(): Either[AppError, Config] = load(ConfigFactory.load())
  def load(typeSafeConfig: TypeSafeConfig): Either[AppError, Config] = {
    lazy val auth: Auth = Auth(typeSafeConfig.getString("app.authorization"))
    lazy val cookie: Cookie = {
      val source = Source.fromResource(typeSafeConfig.getString("app.cookieFile"))
      val cookie = Cookie(source.mkString)
      source.close()
      cookie
    }

    val errorOr = for {
      realm <- Either.catchNonFatal(typeSafeConfig.getString("app.realmId")).leftMap(_.getMessage)
      auditUrl <- Uri.parse(typeSafeConfig.getString("app.audit.url"))
      accountUrl <- Uri.parse(typeSafeConfig.getString("app.online.accountUrl"))
      itemUrl <- Uri.parse(typeSafeConfig.getString("app.online.itemUrl"))
      invoiceUrl <- Uri.parse(typeSafeConfig.getString("app.online.invoiceUrl"))
      paymentUrl <- Uri.parse(typeSafeConfig.getString("app.online.paymentUrl"))
      baseUrl <- Uri.parse(typeSafeConfig.getString("app.online.baseUrl"))
      batchUrl <- Uri.parse(typeSafeConfig.getString("app.online.batchUrl"))
      queryUrl <- Uri.parse(typeSafeConfig.getString("app.online.queryUrl"))
      batchSize <- Either.catchNonFatal(typeSafeConfig.getInt("app.audit.batchSize")).leftMap(_.getMessage)
      fromDate <- Either.catchNonFatal(ZonedDateTime.parse(typeSafeConfig.getString("app.recoverDateRange.from"))).leftMap(_.getMessage)
      toDate <- Either.catchNonFatal(ZonedDateTime.parse(typeSafeConfig.getString("app.recoverDateRange.to"))).leftMap(_.getMessage)
      depositUrl <- Uri.parse(typeSafeConfig.getString("app.online.depositUrl"))
    } yield {
      Config(RealmId(realm), auth, cookie, baseUrl, auditUrl, itemUrl, accountUrl, invoiceUrl, paymentUrl, batchUrl, queryUrl, depositUrl, BatchSize(batchSize), DateRange(fromDate, toDate))
    }

    errorOr.leftMap(LoadError(_))
  }
}
