{- | 読み取りモデル：仮想帳簿（設計書 6.24.8、MG16・MG17）。

起点・正本との差分・古くなったかを示す。すべての出力に仮想帳簿であることと
起点を付ける。
-}
module Query.SandboxView
    ( SandboxView (..)
    , sandboxView
    )
where

import Data.Map.Strict (Map)
import Data.Text (Text)

import Data.Map.Strict qualified as Map

import Domain.Book (BookState, bookHead, bookLedger)
import Domain.Book.Account (AccountId)
import Domain.Event (DomainEvent (..))
import Domain.Ledger.JournalEntry (deriveNetByAccount)
import Domain.Management.Tags (SandboxId)
import Domain.Sandbox
    ( SandboxBook
    , sandboxBase
    , sandboxEventCount
    , sandboxEvents
    , sandboxId
    , sandboxName
    , sandboxOutputLabel
    , sandboxState
    )
import Domain.Shared.Id (Id, Kind (..))


data SandboxView = SandboxView {
    svId :: SandboxId
    , svName :: Text
    , svBase :: Maybe (Id 'KTx)
    , svLabel :: Text
    , svStale :: Maybe (Id 'KTx)
    -- ^ 起点の後に正本が進んでいれば、正本の末端
    , svEventCount :: Int
    , svDifferences :: [(Text, Int)]
    -- ^ イベントの種類ごとの件数（意味的差分の要約）
    , svBalanceDifferences :: [(AccountId, Integer)]
    -- ^ 科目ごとの残高差分（仮想帳簿 − 正本）
    }
    deriving stock (Eq, Show)


-- | @canonical@ は現在の正本、@base@ は起点の状態。
sandboxView :: BookState -> SandboxBook -> SandboxView
sandboxView canonical sandbox =
    sandboxViewFrom canonical canonical sandbox


-- | 起点の状態と現在の正本が違う場合。
sandboxViewFrom :: BookState -> BookState -> SandboxBook -> SandboxView
sandboxViewFrom base canonical sandbox =
    SandboxView {
        svId = sandboxId sandbox
        , svName = sandboxName sandbox
        , svBase = sandboxBase sandbox
        , svLabel = sandboxOutputLabel sandbox
        , svStale =
            if bookHead canonical /= sandboxBase sandbox
                then bookHead canonical
                else Nothing
        , svEventCount = sandboxEventCount sandbox
        , svDifferences = Map.toList differenceCounts
        , svBalanceDifferences =
            [ (account, amount)
            | (account, amount) <- Map.toList balanceDifferences
            , amount /= 0
            ]
        }
    where
        differenceCounts :: Map Text Int
        differenceCounts =
            Map.fromListWith (+) [(eventKind event, 1) | event <- sandboxEvents sandbox]
        derived = sandboxState base sandbox
        balanceDifferences =
            Map.unionWith
                (+)
                (deriveNetByAccount (bookLedger derived))
                (Map.map negate (deriveNetByAccount (bookLedger canonical)))


eventKind :: DomainEvent -> Text
eventKind = \case
    AccountEvent _ -> "account"
    PeriodEvent _ -> "period"
    JournalEvent _ -> "journal"
    ClearingEvent _ -> "clearing"
    EvidenceEvent _ -> "evidence"
    FactEvent _ -> "fact"
    PolicyEvent _ -> "policy"
    AssessmentEvent _ -> "assessment"
    LegalRuleEvent _ -> "legal-rule"
    DecisionEvent _ -> "decision"
    IngestionEvent _ -> "ingestion"
    ReconciliationEvent _ -> "reconciliation"
    AssetEvent _ -> "asset"
    BookEvent _ -> "book"
    ClosingEvent _ -> "closing"
    ReportEvent _ -> "report"
    OfficeEvent _ -> "office"
    CounterpartyEvent _ -> "counterparty"
    JournalTemplateEvent _ -> "journal-template"
    ContractEvent _ -> "contract"
    TaxpayerEvent _ -> "taxpayer"
    PreservationEvent _ -> "preservation"
    StorageEvent _ -> "storage"
    TaxEvent _ -> "tax"
    RedactionEvent _ -> "redaction"
    MembershipEvent _ -> "membership"
    ActorEvent _ -> "actor"
    ManagementEvent _ -> "management"
