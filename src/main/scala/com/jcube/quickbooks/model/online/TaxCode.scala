package com.jcube.quickbooks.model.online

import com.jcube.quickbooks.model.TaxCodeId
import io.circe.Decoder
import io.circe.generic.semiauto._

import java.time.LocalDateTime

// Case Classes
case class TaxRateDetail(TaxRateRef: TaxRateRef, TaxTypeApplicable: String, TaxOrder: Int)

case class SalesTaxRateList(TaxRateDetail: List[TaxRateDetail])

case class TaxCode(
                    Name: String,
                    Description: String,
                    Active: Boolean,
                    //Hidden: Boolean,
                    //                    Taxable: Boolean,
                    //                    TaxGroup: Boolean,
                    SalesTaxRateList: SalesTaxRateList,
                    //                    PurchaseTaxRateList: PurchaseTaxRateList,
                    //                    TaxCodeConfigType: String,
                    //                    domain: String,
                    //                    sparse: Boolean,
                    Id: TaxCodeId,
                    //                    SyncToken: String,
                    //                    MetaData: MetaData
                  )


object TaxCode {
  implicit val decoder: Decoder[TaxCode] = deriveDecoder

  case class QueryResponse(TaxCode: List[TaxCode])

  case class Response(QueryResponse: QueryResponse)

  object QueryResponse {
    implicit val decoder: Decoder[QueryResponse] = deriveDecoder
  }

  object Response {
    implicit val decoder: Decoder[Response] = deriveDecoder
  }

}

object TaxRateDetail {
  implicit val decoder: Decoder[TaxRateDetail] = deriveDecoder
}

object SalesTaxRateList {
  implicit val decoder: Decoder[SalesTaxRateList] = deriveDecoder
}
