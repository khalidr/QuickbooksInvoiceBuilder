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

  object Customer845 {
    lazy val r_1961_auditJson: String = Using.resource(Source.fromResource("customer845/auditRecord_R1961.json")) { s =>
      s.getLines().mkString("\n")
    }

    lazy val r_1870_auditJson: String = Using.resource(Source.fromResource("customer845/auditRecord_R1870.json")) { s =>
      s.getLines().mkString("\n")
    }

    lazy val customer845UnappliedPaymentJson: String = Using.resource(Source.fromResource("customer845/customer845_unappliedPayments.json")) { s =>
      s.getLines().mkString("\n")
    }

    lazy val invoice39542Json: String = Using.resource(Source.fromResource("customer845/invoice_39542.json")) { s =>
      s.getLines().mkString("\n")
    }

    lazy val invoice39608Json:String  = Using.resource(Source.fromResource("customer845/invoice_39608.json")) { s =>
      s.getLines().mkString("\n")
    }
  }

  object Customer1738 {
    lazy val r_4562_auditJson: String = Using.resource(Source.fromResource("customer1738/auditRecord_R4562.json")) { s =>
      s.getLines().mkString("\n")
    }
  }
}
