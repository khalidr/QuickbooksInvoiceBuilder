package com.jcube.quickbooks.services

import cats.effect.Async
import com.jcube.quickbooks.model.Config
import com.jcube.quickbooks.model.audit.AuditRequest.{AuditRequestOffset, DateRange}
import com.jcube.quickbooks.model.audit.{AuditRecords, AuditRequest}
import io.circe.{Decoder, Encoder}

trait AuditRecordService[F[_]] {
  def get(range: DateRange, offset: AuditRequestOffset): F[AuditRecords]
}

object AuditRecordService {
  def apply[F[_] : Async](cfg: Config)(implicit encoder: Encoder[AuditRequest],
                                       auditRecordDecoder: Decoder[AuditRecords]): AuditRecordService[F] =
    new RestService[F] with AuditRecordService[F] {
      override protected def config: Config = cfg

      override def get(range: DateRange, offset: AuditRequestOffset): F[AuditRecords] = {
        val request = AuditRequest(config, range, offset)
        post(request, config.auditUrl)
      }
    }
}
