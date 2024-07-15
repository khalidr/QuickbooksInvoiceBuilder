package com.jcube.quickbooks.services

import cats.effect.testing.scalatest.AsyncIOSpec
import com.jcube.quickbooks.model.Config
import org.scalatest.EitherValues
import org.scalatest.flatspec.AsyncFlatSpec
import org.scalatest.matchers.should.Matchers

trait AsyncUnitSpec extends AsyncFlatSpec with AsyncIOSpec with EitherValues with Matchers {
  lazy val config = Config.load().value
}
