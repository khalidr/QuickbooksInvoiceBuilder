package com.jcube.quickbooks.services

import cats.effect.Async
import cats.implicits.{catsSyntaxApplicativeErrorId, catsSyntaxApplicativeId, catsSyntaxOptionId, toFlatMapOps, toFunctorOps, toTraverseOps}
import com.jcube.quickbooks.model.{Config, GeneralError}
import com.jcube.quickbooks.model.audit.AuditRequest.EventType.{ADD, DELETE, EDIT}
import com.jcube.quickbooks.model.audit.AuditRequest.{AuditRequestOffset, DateRange}
import com.jcube.quickbooks.model.audit.What.AuditId
import com.jcube.quickbooks.model.audit.{AuditIds, AuditRecords, AuditRequest, PageInfo}
import io.circe.{Decoder, Encoder}

import java.time.ZonedDateTime

trait AuditRecordService[F[_]] {
  def getDeletedIds(range: DateRange, offset: AuditRequestOffset): F[AuditIds]

  def getDeletedInvoice(id: AuditId, until: ZonedDateTime): F[AuditRecords]

  def getDeletedInvoices(ids: AuditIds, until: ZonedDateTime): F[(PageInfo, List[AuditRecords])]
}

object AuditRecordService {
  def apply[F[_] : Async](cfg: Config)(implicit encoder: Encoder[AuditRequest]): AuditRecordService[F] =
    new RestService[F] with AuditRecordService[F] {
      override protected def config: Config = cfg

      override def getDeletedIds(range: DateRange, offset: AuditRequestOffset): F[AuditIds] = {
        val request = AuditRequest.forRange(config, range, offset, DELETE)
        val value = post[AuditRequest, AuditRecords](request, config.auditUrl)

        value.map {records =>
          AuditIds(records.pageInfo.some, records.logs.map(_.what.id))
        }
      }

      override def getDeletedInvoice(id: AuditId, until: ZonedDateTime): F[AuditRecords] = {
        implicit val decoder: Decoder[AuditRecords] = AuditRecords.auditRecordsWithTransactionsDecoder
        val request = AuditRequest.forId(cfg, id, until)
        post[AuditRequest, AuditRecords](request, config.auditUrl).map {
          auditRecords =>
            auditRecords.copy(logs =
              auditRecords
                .logs
                .find(l =>
                  List(ADD, EDIT).map(_.entryName).contains(l.what.eventType) && l.what.entity.TRANSACTION.nonEmpty
                ).toList
            )
        }
      }

      override def getDeletedInvoices(ids: AuditIds, until: ZonedDateTime): F[(PageInfo, List[AuditRecords])] =
        ids.auditIds.traverse { auditId =>
          getDeletedInvoice(auditId, until)
        }.flatMap { records =>
          ids.pageInfo match {
            case Some(info) => (info, records).pure
            case _ => GeneralError("PageInfo is empty").raiseError
          }
        }
    }
}
