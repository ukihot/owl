{- | 帳簿に記録されるドメインイベントの和（設計書 4.3, 付録C）。
永続化の単位であり、読み取りモデル（"Owl.Query"）はこの列だけから構築する。
-}
module Owl.Domain.Event
    ( DomainEvent (..)
    , touchedRecords
    , isBookWide
    )
where

import Data.Data (Data, Proxy (..), cast, gmapQ, typeOf, typeRep, typeRepTyCon)
import Data.Set (Set)
import Data.UUID.Types (UUID)
import GHC.Generics (Generic)

import Data.Set qualified as Set

import Owl.Domain.Assessment (AssessmentEvent)
import Owl.Domain.Asset (AssetEvent)
import Owl.Domain.Book.Account (AccountEvent)
import Owl.Domain.Book.Settings (BookEvent)
import Owl.Domain.Clearing.Clearing (ClearingEvent)
import Owl.Domain.Closing (ClosingEvent)
import Owl.Domain.Counterparty (CounterpartyEvent)
import Owl.Domain.Decision (DecisionEvent)
import Owl.Domain.Evidence (EvidenceEvent)
import Owl.Domain.Fact (FactEvent)
import Owl.Domain.Ingestion (IngestionEvent)
import Owl.Domain.Ledger.JournalEntry (JournalEvent)
import Owl.Domain.LegalRule (LegalRuleEvent)
import Owl.Domain.Office (OfficeEvent)
import Owl.Domain.Period.FiscalYear (PeriodEvent)
import Owl.Domain.Policy (PolicyEvent)
import Owl.Domain.Preservation (PreservationEvent)
import Owl.Domain.Reconciliation (ReconciliationEvent)
import Owl.Domain.Redaction (RedactionEvent)
import Owl.Domain.Reporting (ReportEvent)
import Owl.Domain.Shared.Id (Id, Kind (KAccount, KFact))
import Owl.Domain.Storage (StorageEvent)
import Owl.Domain.Tax (TaxEvent)
import Owl.Domain.Taxpayer (TaxpayerEvent)


data DomainEvent
    = AccountEvent AccountEvent
    | PeriodEvent PeriodEvent
    | JournalEvent JournalEvent
    | ClearingEvent ClearingEvent
    | EvidenceEvent EvidenceEvent
    | FactEvent FactEvent
    | PolicyEvent PolicyEvent
    | AssessmentEvent AssessmentEvent
    | LegalRuleEvent LegalRuleEvent
    | DecisionEvent DecisionEvent
    | IngestionEvent IngestionEvent
    | ReconciliationEvent ReconciliationEvent
    | AssetEvent AssetEvent
    | BookEvent BookEvent
    | ClosingEvent ClosingEvent
    | ReportEvent ReportEvent
    | OfficeEvent OfficeEvent
    | CounterpartyEvent CounterpartyEvent
    | TaxpayerEvent TaxpayerEvent
    | PreservationEvent PreservationEvent
    | StorageEvent StorageEvent
    | TaxEvent TaxEvent
    | RedactionEvent RedactionEvent
    deriving stock (Data, Eq, Generic, Show)


{- | イベントが言及する記録の識別子（統合の競合 MG1 の判定。設計書 9.11.7）。

変更した記録だけでなく、参照した記録も含める（保守的な規則：同じ事実への判断・同じ資源の償却などの二重処理も競合とする）。
勘定科目は除く。科目の変更は帳簿全体に効く記録（'isBookWide'）として扱い、科目の使用は競合にしない。
-}
touchedRecords :: DomainEvent -> Set UUID
touchedRecords = go
    where
        go :: Data d => d -> Set UUID
        go x
            | typeOf x == typeRep (Proxy :: Proxy (Id 'KAccount)) = Set.empty
            | typeRepTyCon (typeOf x) == idCon = Set.fromList (concat (gmapQ (maybe [] pure . cast) x))
            | otherwise = mconcat (gmapQ go x)
        idCon = typeRepTyCon (typeRep (Proxy :: Proxy (Id 'KFact)))


-- | 帳簿全体に効く記録（勘定科目・会計年度・方針・法令の規則の組・納税者の属性・帳簿の設定・締め）。統合の競合 MG2 の判定に使う。
isBookWide :: DomainEvent -> Bool
isBookWide = \case
    AccountEvent _ -> True
    PeriodEvent _ -> True
    PolicyEvent _ -> True
    LegalRuleEvent _ -> True
    TaxpayerEvent _ -> True
    BookEvent _ -> True
    ClosingEvent _ -> True
    _ -> False
