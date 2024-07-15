package com.jcube.quickbooks.services

import cats.effect.IO
import com.jcube.quickbooks.model.online.ItemRecord
import com.jcube.quickbooks.model.Config.{Auth, Cookie}
import com.typesafe.config.ConfigFactory
import org.scalatest.EitherValues
import org.scalatest.flatspec.{AnyFlatSpec, AsyncFlatSpec}
import sttp.model.Uri

import scala.io.Source
import cats.effect.instances._
import cats.effect.testing.scalatest.AsyncIOSpec
import com.jcube.quickbooks.model.Config
import com.jcube.quickbooks.model.online.ItemRecord.ItemId
import io.circe.generic.auto.exportDecoder
import org.scalatest.matchers.should.Matchers

import scala.concurrent.Future

class ItemServiceSpec extends AsyncUnitSpec {

  "ItemService" should "work" in {

    val itemService = ItemService[IO](config)

    itemService.get(ItemId("320")).asserting { r => r.Item.FullyQualifiedName should not be empty }
  }

  it should "work agian" ignore {

    val str =
      """
        |{"Item":{"Name":"Administration Fees","Active":true,"FullyQualifiedName":"Administration Fees","Taxable":false,"UnitPrice":0,"Type":"Service","IncomeAccountRef":{"value":"144","name":"4400 Other Production Services"},"PurchaseCost":0,"TrackQtyOnHand":false,"domain":"QBO","sparse":false,"Id":"320","SyncToken":"1","MetaData":{"CreateTime":"2018-02-24T15:29:17-08:00","LastUpdatedTime":"2023-01-03T17:02:35-08:00"}},"time":"2024-07-13T06:33:06.590-07:00"}
        |""".stripMargin


    import io.circe.syntax._
    import io.circe.parser._

    //decode[ItemRecord](str)

    Future.successful(succeed)
  }

}
