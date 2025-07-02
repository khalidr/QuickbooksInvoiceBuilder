package com.jcube.quickbooks.reporting

import cats.implicits.{toBifunctorOps, toTraverseOps}
import com.jcube.quickbooks.model.audit.AuditRecords
import com.jcube.quickbooks.model.{AppError, LoadError}
import io.circe.parser._
import io.circe.syntax.{EncoderOps, _}

import java.nio.file.Path
import scala.io.Source
import scala.util.Using

object LoadAuditRecords {

  def apply(path: Path): Either[AppError, List[AuditRecords]] =
    Using.resource(Source.fromFile(path.toFile)) { source =>
      source.getLines().toList.traverse { line =>
        decode[AuditRecords](line.trim).leftMap {e => LoadError(s"Failed to Parse auditlog file on line $line", Some(e))}
      }
    }
}
