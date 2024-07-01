package com.jcube.quickbooks.model

import java.time.ZonedDateTime

case class CurrencyRef(name: String, value: String)

case class Account(
                    FullyQualifiedName: String,
//                    domain: String,
//                    Name: String,
//                    Classification: String,
//                    AccountSubType: String,
//                    CurrencyRef: CurrencyRef,
//                    CurrentBalanceWithSubAccounts: Double,
//                    sparse: Boolean,
//                    MetaData: MetaData,
//                    AccountType: String,
//                    CurrentBalance: Double,
//                    Active: Boolean,
//                    SyncToken: String,
                    Id: String,
 //                   SubAccount: Boolean
                  )

case class AccountRoot(Account: Account, time: ZonedDateTime)