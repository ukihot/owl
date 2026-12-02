{- | 帳簿に記録されるドメインイベントの和（設計書 4.3, 付録C）。
永続化の単位であり、読み取りモデル（"Owl.Query"）はこの列だけから構築する。
-}
module Owl.Domain.Event
    ( DomainEvent (..)
    )
where

import Owl.Domain.Book.Account (AccountEvent)
import Owl.Domain.Clearing.Clearing (ClearingEvent)
import Owl.Domain.Ledger.JournalEntry (JournalEvent)
import Owl.Domain.Period.FiscalYear (PeriodEvent)


data DomainEvent
    = AccountEvent AccountEvent
    | PeriodEvent PeriodEvent
    | JournalEvent JournalEvent
    | ClearingEvent ClearingEvent
    deriving stock (Eq, Show)
