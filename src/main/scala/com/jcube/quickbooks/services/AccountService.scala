package com.jcube.quickbooks.services

import cats.effect.Async
import com.jcube.quickbooks.model.Account.AccountId
import com.jcube.quickbooks.model.{AccountRecord, Config}
import io.circe.Decoder
import sttp.model.Uri

trait AccountService[F[_]] extends RestService[F, AccountRecord, AccountId] {
  def baseUrl: Uri = config.accountUri
}

object AccountService {
  def apply[F[_]: Async](cfg: Config)(implicit decoder: Decoder[AccountRecord]): AccountService[F] = new AccountService[F] {
    override def config: Config = cfg

  }
}
