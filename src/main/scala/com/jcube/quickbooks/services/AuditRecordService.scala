package com.jcube.quickbooks.services

import cats.effect.Async
import cats.implicits.{catsSyntaxApplicativeErrorId, catsSyntaxApplicativeId, catsSyntaxFlatMapOps, catsSyntaxOptionId, toFlatMapOps, toFunctorOps, toTraverseOps}
import com.jcube.quickbooks.InvoiceCsvLogger
import com.jcube.quickbooks.model.audit.AuditRequest.EventType.DELETE
import com.jcube.quickbooks.model.audit.AuditRequest.{AuditRequestOffset, DateRange}
import com.jcube.quickbooks.model.audit.What.AuditId
import com.jcube.quickbooks.model.audit.{AuditIds, AuditRecords, AuditRequest, PageInfo}
import com.jcube.quickbooks.model.{Config, GeneralError}
import io.circe.Encoder

import java.time.ZonedDateTime

trait AuditRecordService[F[_]] {
  def getDeletedRecordIds(range: DateRange, offset: AuditRequestOffset): F[AuditIds]

  def getDeletedRecord(id: AuditId, until: ZonedDateTime): F[Option[AuditRecords]]

  def getDeletedRecords(ids: AuditIds, until: ZonedDateTime): F[(PageInfo, List[AuditRecords])]
}

object AuditRecordService {
  def apply[F[_] : Async](cfg: Config, invoiceAuditIdLogger: InvoiceCsvLogger[F])(implicit encoder: Encoder[AuditRequest]): AuditRecordService[F] =
    new RestService[F] with AuditRecordService[F] {
      override protected def config: Config = cfg

      override def getDeletedRecordIds(range: DateRange, offset: AuditRequestOffset): F[AuditIds] = {
        val request = AuditRequest.forRange(config, range, offset, DELETE)
        val value = post[AuditRequest, AuditRecords](request, config.auditUrl)

        value.map {
          AuditRecords.toAuditIds
        }
      }

      override def getDeletedRecord(id: AuditId, until: ZonedDateTime): F[Option[AuditRecords]] = {
        val request = AuditRequest.forId(cfg, id, until)
        val auditRecordsF = post[AuditRequest, AuditRecords](request, config.auditUrl).map {
          auditRecords =>
            auditRecords.copy(logs =
              auditRecords
                .logs
                .filter(log =>
                  !log.what.eventType.contains(DELETE) && log.what.entity.TRANSACTION.nonEmpty
                )
            )
        }

        auditRecordsF.flatMap {
          records =>
            if (records.logs.flatMap(_.what.entity.DOC_NUM.toList).distinct.forall {
              docNum => docNum.forall(_.isDigit) && docNum.length > 5
            })
              invoiceAuditIdLogger
                .logFailure(
                  id,
                  records.logs.flatMap(_.what.entity.TRANSACTION.toList.flatMap(_.lines.map(_.customerId))).headOption,
                  records.logs.headOption.flatMap(_.what.entity.DOC_NUM),
                  "Skipping Deleted Nexodus Invoice.") >>
                Option.empty[AuditRecords].pure
            else {
              records.some.pure
            }
        }
      }

      override def getDeletedRecords(ids: AuditIds, until: ZonedDateTime): F[(PageInfo, List[AuditRecords])] =
        ids.auditIds.traverse { auditId =>
          getDeletedRecord(auditId, until)
        }.flatMap { records =>
          ids.pageInfo match {
            case Some(info) => (info, records.flatMap(_.toList)).pure
            case _ => GeneralError("PageInfo is empty").raiseError
          }
        }
    }
}

//3760
//2
