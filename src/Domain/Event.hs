{- | 帳簿に記録されるドメインイベントの和（設計書 4.3, 付録C）。
永続化の単位であり、読み取りモデル（"Query"）はこの列だけから構築する。
-}
module Domain.Event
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

import Domain.Actor.Registry (ActorEvent (..))
import Domain.Assessment (AssessmentEvent)
import Domain.Asset (AssetEvent)
import Domain.Book.Account (AccountEvent)
import Domain.Book.Settings (BookEvent)
import Domain.Clearing.Clearing (ClearingEvent)
import Domain.Closing (ClosingEvent)
import Domain.Contract (ContractEvent)
import Domain.Decision (DecisionEvent)
import Domain.Evidence (EvidenceEvent)
import Domain.Fact (FactEvent)
import Domain.Ingestion (IngestionEvent)
import Domain.Ledger.JournalEntry (JournalEvent)
import Domain.LegalRule (LegalRuleEvent)
import Domain.Management (ManagementEvent)
import Domain.Master.Counterparty (CounterpartyEvent)
import Domain.Master.JournalTemplate (JournalTemplateEvent)
import Domain.Master.Office (OfficeEvent)
import Domain.Membership (MembershipEvent)
import Domain.Period.FiscalYear (PeriodEvent)
import Domain.Policy (PolicyEvent)
import Domain.Preservation (PreservationEvent)
import Domain.Reconciliation (ReconciliationEvent)
import Domain.Redaction (RedactionEvent)
import Domain.Reporting (ReportEvent)
import Domain.Shared.Id (Id, Kind (KAccount, KFact))
import Domain.Storage (StorageEvent)
import Domain.Tax (TaxEvent)
import Domain.Taxpayer (TaxpayerEvent)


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
    | JournalTemplateEvent JournalTemplateEvent
    | ContractEvent ContractEvent
    | TaxpayerEvent TaxpayerEvent
    | PreservationEvent PreservationEvent
    | StorageEvent StorageEvent
    | TaxEvent TaxEvent
    | RedactionEvent RedactionEvent
    | MembershipEvent MembershipEvent
    | ActorEvent ActorEvent
    | ManagementEvent ManagementEvent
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
    MembershipEvent _ -> True
    -- 利用者の構成・方針・招待は帳簿全体に効く。サインイン・サインアウトは
    -- 会計上の記録に触れないので統合の競合にしない（6.25.3）。
    ActorEvent (ActorSignedIn _) -> False
    ActorEvent (ActorSignedOut _) -> False
    ActorEvent _ -> True
    _ -> False
