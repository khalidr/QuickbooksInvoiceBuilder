package com.jcube.quickbooks.model.online

case class CustomerRef(
                        value: String,
                        name: Option[String]
                      )

object  CustomerRef {
  def forId(id: String): CustomerRef  = CustomerRef(id, None)
}
