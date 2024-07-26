package com.jcube.quickbooks.model.online

import java.time.ZonedDateTime

case class MetaData(
                     CreateTime: ZonedDateTime,
                     LastModifiedByRef: Option[LastModifiedByRef] = None,
                     LastUpdatedTime: ZonedDateTime
                   )

case class LastModifiedByRef(value: String)
