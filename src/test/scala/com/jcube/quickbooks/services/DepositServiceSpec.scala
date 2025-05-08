package com.jcube.quickbooks.services

import cats.effect.IO
import com.jcube.quickbooks.model.Config
import com.jcube.quickbooks.model.online.Deposit.DepositId
import com.jcube.quickbooks.model.online.DepositResponse
import io.circe.literal.JsonStringContext

import scala.Right

class DepositServiceSpec extends AsyncUnitSpec {

  "DepositService" should "fetch a real deposit" in {
    val updatedConfig = Config.load().value

    val depositService = DepositService[IO](updatedConfig)

    depositService.getDeposit(DepositId("8019")).asserting { depositResponse =>
      depositResponse.Id shouldBe DepositId("8019")
    }
  }

  it should "parse a deposit" in {
    val js = json"""{"Deposit":{"DepositToAccountRef":{"value":"68","name":"BOA Checking"},"TotalAmt":35.00,"domain":"QBO","sparse":false,"Id":"20475","SyncToken":"0","MetaData":{"CreateTime":"2022-12-22T17:00:07-08:00","LastUpdatedTime":"2022-12-22T17:00:07-08:00"},"TxnDate":"2022-12-22","CurrencyRef":{"value":"USD","name":"United States Dollar"},"PrivateNote":"System-recorded deposit for QuickBooks Payments","Line":[{"Amount":35.00,"LinkedTxn":[{"TxnId":"20460","TxnType":"Payment","TxnLineId":"0"}]}]},"time":"2025-03-15T09:45:18.358-07:00"}"""

    js.as[DepositResponse] shouldBe a [Right[_,_]]
    succeed
  }
}
