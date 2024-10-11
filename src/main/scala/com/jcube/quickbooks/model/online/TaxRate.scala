package com.jcube.quickbooks.model.online

import com.jcube.quickbooks.model.TaxRateId
import io.circe.Decoder
import io.circe.generic.semiauto._

case class TaxRate(
                    RateValue: Double,
                    Name: String,
                    Active: Boolean,
                    Id: TaxRateId,
                    Description: String
                  )

case class QueryResponse(TaxRate: List[TaxRate])

case class TaxRateQueryResponse(QueryResponse: QueryResponse)

object TaxRateQueryResponse {
    implicit val taxRateDecoder: Decoder[TaxRate] = deriveDecoder[TaxRate]
    implicit val queryResponseDecoder: Decoder[QueryResponse] = deriveDecoder[QueryResponse]
    implicit val rootDecoder: Decoder[TaxRateQueryResponse] = deriveDecoder[TaxRateQueryResponse]
}
