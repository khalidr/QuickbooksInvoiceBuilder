package com.jcube.quickbooks.model

import com.jcube.quickbooks.model.audit.AuditRecords
import com.jcube.quickbooks.model.audit.DetailType.TAX
import com.jcube.quickbooks.model.audit.DetailType
import io.circe.parser._
import org.scalatest._
import org.scalatest.flatspec._
import org.scalatest.matchers.should.Matchers
import enumeratum._

import scala.io.Source

class Spec extends AnyFlatSpec with Matchers with EitherValues {

  it should "parse an auditRecord" in {
    val source = Source.fromFile("random_audit.json")
    val jsonStr = source.mkString
    source.close()

    val recordsOrError = decode[AuditRecords](jsonStr)
    val records = recordsOrError.value

    println("******************** what.entity.TRANSACTION.`type`")
    println(records.logs.map(_.what.entity.TRANSACTION.`type`).distinct.mkString("\n"))
    println("******************** what.eventType")
    println(records.logs.map(_.what.eventType).distinct.mkString("\n"))
    println("******************** line types")
    println(records.logs.flatMap(_.what.entity.TRANSACTION.lines.map(_.`type`)).flatten.distinct)
    println("******************** line detailTypes")
    records.logs.flatMap(_.what.entity.TRANSACTION.lines.map(_.detailType)).flatten.distinct shouldBe List(TAX)
    println("******************** itemRateType")
    println(records.logs.flatMap(_.what.entity.TRANSACTION.lines.map(_.itemRateType)).flatten.distinct)
    succeed
  }

  it should "parse an enum" in {
    import io.circe.generic.auto._
    import enumeratum._

    val str =
      """
        |{
        |"detailType":"TAX"
        |}
        |""".stripMargin


    decode[Foo](str).value shouldBe Foo(detailType = TAX)
  }
}

case class Foo(detailType: DetailType)
