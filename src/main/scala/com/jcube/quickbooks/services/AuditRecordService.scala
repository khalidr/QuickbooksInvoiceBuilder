package com.jcube.quickbooks.services

import cats.Parallel
import cats.effect.Async
import cats.effect.std.Semaphore
import cats.implicits.{catsSyntaxApplicativeError, catsSyntaxApplicativeId, catsSyntaxFlatMapOps, catsSyntaxOptionId, catsSyntaxParallelTraverse1, toFlatMapOps, toFunctorOps}
import com.jcube.quickbooks.model.Config
import com.jcube.quickbooks.model.audit.AuditRequest.AuditRequestOffset
import com.jcube.quickbooks.model.audit.AuditRequest.EventType.DELETE
import com.jcube.quickbooks.model.audit.What.AuditId
import com.jcube.quickbooks.model.audit.{AuditIds, AuditRecords, AuditRequest, PageInfo}
import com.jcube.quickbooks.reporting.InvoiceCsvLogger
import io.circe.Encoder
import org.typelevel.log4cats.slf4j.Slf4jLogger

import java.time.ZonedDateTime

trait AuditRecordService[F[_]] {
  def getDeletedRecordIds(offset: AuditRequestOffset): F[AuditIds]

  def getDeletedRecord(id: AuditId, until: ZonedDateTime): F[Option[AuditRecords]]

  def getDeletedRecords(ids: AuditIds, until: ZonedDateTime): F[(PageInfo, List[AuditRecords])]
}

object AuditRecordService {
  def apply[F[_] : Async : Parallel](cfg: Config, invoiceAuditIdLogger: InvoiceCsvLogger[F])(implicit encoder: Encoder[AuditRequest]): AuditRecordService[F] =
    new RestService[F] with AuditRecordService[F] {
      private val logger = Slf4jLogger.getLogger

      override protected def config: Config = cfg

      private val semaphore = Semaphore[F](8)

      override def getDeletedRecordIds(offset: AuditRequestOffset): F[AuditIds] = {
        val request = AuditRequest.forRange(config, config.dateRange, offset, DELETE)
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
            if (records.logs.map(_.when.createdDate).distinct.minOption.exists(minCreatedDate => config.dateRange.dateIsIn(minCreatedDate)))
              invoiceAuditIdLogger
                .logFailure(
                  id,
                  records.logs.flatMap(_.what.entity.TRANSACTION.toList.flatMap(_.lines.map(_.customerId))).headOption,
                  records.logs.headOption.flatMap(_.what.entity.DOC_NUM),
                  "Skipping Nexodus Audit Record") >>
                Option.empty[AuditRecords].pure
            else {
              records.some.pure
            }
        }
      }

      override def getDeletedRecords(ids: AuditIds, until: ZonedDateTime): F[(PageInfo, List[AuditRecords])] = {
        if (ids.auditIds.isEmpty) {
          logger.info("AuditId list is empty") >>
            (PageInfo(0, 0, 0), List.empty[AuditRecords]).pure
        } else {
          semaphore.flatMap { sem =>
            ids.auditIds.parTraverse { auditId =>

              for {
                _ <- sem.acquire
                records <- getDeletedRecord(auditId, until)
                  .recoverWith {
                    case error =>
                      logger.warn(error)(s"Error while getting DeletedRecords for $auditId") >>
                        invoiceAuditIdLogger.logFailure(auditId, None, error) >>
                        Option.empty[AuditRecords].pure
                  }
                _ <- sem.release
              } yield records

            }.flatMap { records =>
              ids.pageInfo match {
                case Some(info) => (info, records.flatMap(_.toList)).pure
                case _ => (PageInfo(0, 0, 0) -> records.flatMap(_.toList)).pure //GeneralError("PageInfo is empty").raiseError
              }
            }
          }
        }
      }
    }
}

//3760
//2
