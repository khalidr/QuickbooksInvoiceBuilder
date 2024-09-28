package com.jcube.quickbooks.model

import cats.effect.{Async, IO}
import cats.implicits._
import com.jcube.quickbooks.model.audit.{AuditRecords, DetailType}
import com.jcube.quickbooks.model.audit.DetailType.TAX
import io.circe.generic.auto._
import io.circe.parser._
import org.scalatest.OptionValues.convertOptionToValuable
import org.scalatest._
import org.scalatest.flatspec._
import org.scalatest.matchers.should.Matchers

import scala.io.Source

class Spec extends AnyFlatSpec with Matchers with EitherValues {

  it should "parse an auditRecord" ignore {
    val source = Source.fromFile("audit.json")
    val jsonStr = source.mkString
    source.close()

    val recordsOrError = decode[AuditRecords](jsonStr)
    val records = recordsOrError.value

//    println("******************** what.entity.TRANSACTION.`type`")
//    println(records.logs.map(_.what.entity.TRANSACTION.value.`type`).distinct.mkString("\n"))
//    println("******************** what.eventType")
//    println(records.logs.map(_.what.eventType).distinct.mkString("\n"))
//    println("******************** transaction types")
//    println(records.logs.flatMap(_.what.entity.TRANSACTION.toList.map(_.`type`)).distinct)
//
//    println("******************** line types")
//    println(records.logs.flatMap(_.what.entity.TRANSACTION.toList.flatMap(_.lines.map(_.`type`))).flatten.distinct)
//    println("******************** line detailTypes")
//    records.logs.flatMap(_.what.entity.TRANSACTION.value.lines.map(_.detailType)).flatten.distinct shouldBe List(TAX)
//    println("******************** itemRateType")
//    println(records.logs.flatMap(_.what.entity.TRANSACTION.value.lines.map(_.itemRateType)).flatten.distinct)
//    println("******************** LIST_TYPE_ID")
//    //println(records.logs.map(_.what.entity.LIST_TYPE_ID).distinct)
//    println("******************** ACTION_TYPE_ID")
//    //println(records.logs.map(_.what.entity.ACTION_TYPE_ID).distinct)
//    println(records.logs.map(_.what.entity.DOC_NUM).distinct)

    println("******************* accountReceivablePaidState")
    println(records.logs.flatMap(_.what.entity.TRANSACTION.toList.flatMap(_.lines.flatMap(_.accountReceivablePaidState.toList))).distinct)
    succeed
  }

  it should "parse an enum" in {
    import io.circe.generic.auto._

    val str =
      """
        |{
        |"detailType":"TAX"
        |}
        |""".stripMargin


    decode[Foo](str).value shouldBe Foo(detailType = TAX)
  }



  it should "work" in {
    List(1, 2,4).parTraverse {i =>
      Async[IO].pure(i * 2)
    }
  }
}

case class Foo(detailType: DetailType)
