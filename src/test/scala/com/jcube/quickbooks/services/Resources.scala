package com.jcube.quickbooks.services

import scala.io.Source
import scala.util.Using

object Resources {
  lazy val singleItemJson: String = Using.resource(Source.fromResource("SingleItem.json")) { s =>
    s.getLines().mkString("\n")
  }

  lazy val itemsJson: String = Using.resource(Source.fromResource("items.json")) { s =>
    s.getLines().mkString("\n")
  }

  lazy val singleAccountJson: String = Using.resource(Source.fromResource("SingleAccount.json")) { s =>
    s.getLines().mkString("\n")
  }

  lazy val singleAuditJson: String = Using.resource(Source.fromResource("SingleAudit.json")) { s =>
    s.getLines().mkString("\n")
  }

  lazy val deletedSingleAuditJson: String = Using.resource(Source.fromResource("DeletedSingleAudit.json")) { s =>
    s.getLines().mkString("\n")
  }

  lazy val r_1815_auditJson: String = Using.resource(Source.fromResource("R_1815_audit.json")) { s =>
    s.getLines().mkString("\n")
  }
}
