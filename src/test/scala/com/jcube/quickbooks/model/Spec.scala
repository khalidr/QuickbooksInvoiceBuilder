package com.jcube.quickbooks.model
import com.jcube.quickbooks.model.audit.AuditRecords
import io.circe.*
import io.circe.parser.*
import org.scalatest.*
import org.scalatest.flatspec.*
import org.scalatest.matchers.*
import org.scalatest.matchers.should.Matchers

import scala.io.Source

class Spec extends AnyFlatSpec with Matchers with EitherValues {

  it should "parse an auditRecord" in {
    val jsonStr = Source.fromFile("audit.json").mkString

    val recordsOrError = decode[AuditRecords](jsonStr)
    val records = recordsOrError.value

    println("******************** what.entity.TRANSACTION.`type`")
    println(records.logs.map(_.what.entity.TRANSACTION.`type`).distinct.mkString("\n"))
    println("******************** what.eventType")
    println(records.logs.map(_.what.eventType).distinct.mkString("\n"))
    succeed
  }
}
