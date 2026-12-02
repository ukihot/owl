{- | 帳簿に記録されるドメインイベントの和（設計書 4.3, 付録C）。
永続化の単位であり、読み取りモデル（"Owl.Query"）はこの列だけから構築する。
-}
module Owl.Domain.Event
    ( DomainEvent (..)
    )
where

import Owl.Domain.Asset (AssetEvent)
import Owl.Domain.Book.Account (AccountEvent)
import Owl.Domain.Book.Settings (BookEvent)
import Owl.Domain.Clearing.Clearing (ClearingEvent)
import Owl.Domain.Closing (ClosingEvent)
import Owl.Domain.Decision (DecisionEvent)
import Owl.Domain.Evidence (EvidenceEvent)
import Owl.Domain.Fact (FactEvent)
import Owl.Domain.Ingestion (IngestionEvent)
import Owl.Domain.Ledger.JournalEntry (JournalEvent)
import Owl.Domain.Period.FiscalYear (PeriodEvent)
import Owl.Domain.Policy (PolicyEvent)
import Owl.Domain.Reconciliation (ReconciliationEvent)
import Owl.Domain.Reporting (ReportEvent)


data DomainEvent
    = AccountEvent AccountEvent
    | PeriodEvent PeriodEvent
    | JournalEvent JournalEvent
    | ClearingEvent ClearingEvent
    | EvidenceEvent EvidenceEvent
    | FactEvent FactEvent
    | PolicyEvent PolicyEvent
    | DecisionEvent DecisionEvent
    | IngestionEvent IngestionEvent
    | ReconciliationEvent ReconciliationEvent
    | AssetEvent AssetEvent
    | BookEvent BookEvent
    | ClosingEvent ClosingEvent
    | ReportEvent ReportEvent
    deriving stock (Eq, Show)
