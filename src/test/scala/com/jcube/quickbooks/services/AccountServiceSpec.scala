package com.jcube.quickbooks.services

import cats.effect.IO
import com.jcube.quickbooks.model.Account.AccountId
import io.circe.generic.auto.exportDecoder

class AccountServiceSpec extends AsyncUnitSpec {

  val accountService: AccountService[IO] = AccountService[IO](config)
  "AccountService" should "fetch an account" in {
    accountService.get(AccountId("358")).asserting {
      _.Account.FullyQualifiedName should not be empty
    }
  }
}
