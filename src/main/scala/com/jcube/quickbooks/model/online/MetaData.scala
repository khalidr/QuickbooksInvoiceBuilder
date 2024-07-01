package com.jcube.quickbooks.model.online

import java.time.ZonedDateTime

case class MetaData(
                     createTime: ZonedDateTime,
                     lastModifiedByRef: Option[LastModifiedByRef] = None,
                     lastUpdatedTime: ZonedDateTime
                   )

case class LastModifiedByRef(value: String)