{- | 読み取りモデル：未消込明細（設計書 4.4, 6.9）。

「この債権債務はいくら残っているか」「何によって決済されたか」「その決済は取り消されていないか」
「そもそも何から発生したか」に、根拠付きで答える。
ドメインイベント列だけから射影し、書き込み側の状態（"Domain.Clearing"）に依存しない。
-}
module Query.OpenItemView
    ( OpenItemStatus (..)
    , Settlement (..)
    , WithdrawnSettlement (..)
    , OpenItemView (..)
    , OpenItemProjection
    , emptyOpenItemProjection
    , applyEvent
    , findOpenItemView
    )
where

import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Time.Calendar (Day)

import Data.Map.Strict qualified as Map

import Domain.Book.Account
    ( AccountEvent (..)
    , AccountId
    , Side
    , accountId
    , deriveNormalSide
    , openItem
    )
import Domain.Clearing.Clearing
    ( Clearing
    , ClearingEvent (..)
    , ClearingId
    , OpenItemKind (..)
    , allocatedAmount
    , allocationList
    , appliedOn
    , clearingId
    , origination
    , replaces
    , resolution
    )
import Domain.Event
import Domain.Ledger.JournalEntry
    ( EntryId
    , EntryKind (..)
    , EntryStatus (..)
    , LedgerState
    , Origin
    , accountingDate
    , emptyLedger
    , entryKind
    , entryStatus
    , findEntry
    , findLineById
    , lineAccount
    , lineAmount
    , lineSide
    , origin
    , reversedBy
    )
import Domain.Shared.Id (LineId)
import Domain.Shared.Money (minor, toMoney)
import Domain.Shared.Reason

import Domain.Ledger.JournalEntry qualified as Journal


data OpenItemStatus = Open | PartiallyCleared | FullyCleared
    deriving stock (Eq, Show)


-- | 有効な充当一件。どの消込で、相手側のどの明細と、いくら、いつ適用されたか。
data Settlement = Settlement {
    viaClearing :: ClearingId
    , counterpart :: LineId
    , settledAmount :: Integer
    , settledOn :: Day
    }
    deriving stock (Eq, Show)


-- | 取り消された充当。理由と、訂正で置き換えた消込（あれば）を残す。
data WithdrawnSettlement = WithdrawnSettlement {
    withdrawn :: Settlement
    , withdrawalReason :: Reason
    , replacedBy :: Maybe ClearingId
    }
    deriving stock (Eq, Show)


data OpenItemView = OpenItemView {
    viewLine :: LineId
    , viewAccount :: AccountId
    , viewKind :: OpenItemKind
    , original :: Integer
    , remaining :: Integer
    , viewStatus :: OpenItemStatus
    , settledBy :: [Settlement]
    , withdrawnSettlements :: [WithdrawnSettlement]
    , sourceEntry :: EntryId
    , sourceOrigin :: Origin
    }
    deriving stock (Eq, Show)


-- | 消込の記録と、その後に起きたこと（取消の理由・訂正で置き換えた消込）。
data ClearingRecord = ClearingRecord {
    recorded :: Clearing
    , cancellation :: Maybe Reason
    , successor :: Maybe ClearingId
    }


-- | イベントから構築する射影。仕訳はイベントの適用で、科目と消込はこの射影が必要な形で持つ。
data OpenItemProjection = OpenItemProjection {
    openItemAccounts :: Map AccountId Side
    , entries :: LedgerState
    , clearings :: Map ClearingId ClearingRecord
    }


emptyOpenItemProjection :: OpenItemProjection
emptyOpenItemProjection = OpenItemProjection Map.empty emptyLedger Map.empty


applyEvent :: OpenItemProjection -> DomainEvent -> OpenItemProjection
applyEvent p = \case
    AccountEvent (AccountAdded a)
        | openItem a ->
            p {openItemAccounts = Map.insert (accountId a) (deriveNormalSide a) (openItemAccounts p)}
    AccountEvent _ -> p
    PeriodEvent _ -> p
    EvidenceEvent _ -> p
    FactEvent _ -> p
    PolicyEvent _ -> p
    AssessmentEvent _ -> p
    LegalRuleEvent _ -> p
    DecisionEvent _ -> p
    IngestionEvent _ -> p
    ReconciliationEvent _ -> p
    AssetEvent _ -> p
    BookEvent _ -> p
    ClosingEvent _ -> p
    ReportEvent _ -> p
    OfficeEvent _ -> p
    CounterpartyEvent _ -> p
    JournalTemplateEvent _ -> p
    TaxpayerEvent _ -> p
    PreservationEvent _ -> p
    StorageEvent _ -> p
    ContractEvent _ -> p
    TaxEvent _ -> p
    RedactionEvent _ -> p
    MembershipEvent _ -> p
    ActorEvent _ -> p
    JournalEvent e -> p {entries = Journal.applyEvent (entries p) e}
    ClearingEvent (ClearingRecorded c) ->
        p {
            clearings =
                markSuccessor c (Map.insert (clearingId c) (ClearingRecord c Nothing Nothing) (clearings p))
            }
    ClearingEvent (ClearingCancelled i r) ->
        p {clearings = Map.adjust (\rec -> rec {cancellation = Just r}) i (clearings p)}
    where
        markSuccessor c m = maybe m (\old -> Map.adjust (\rec -> rec {successor = Just (clearingId c)}) old m) (replaces c)


{- | 指定した会計日時点の未消込明細。未消込明細でない（未転記・その時点で取消済み・管理対象外の科目）なら Nothing。
後日取り消された仕訳も、取消（反対仕訳の会計日）より前の時点では未消込明細として扱う（FR-HIS-012）。
-}
findOpenItemView :: Day -> LineId -> OpenItemProjection -> Maybe OpenItemView
findOpenItemView asOf l p = do
    (e, ln) <- findLineById l (entries p)
    normal <- Map.lookup (lineAccount ln) (openItemAccounts p)
    if isOpenAsOf e
        then
            let
                originalAmount = minor (toMoney (lineAmount ln))
                (active, cancelled) = settlementsOn l
                settled = sum (map settledAmount active)
                rest = originalAmount - settled
            in
                Just
                    OpenItemView {
                        viewLine = l
                        , viewAccount = lineAccount ln
                        , viewKind = if lineSide ln == normal then Origination else Resolution
                        , original = originalAmount
                        , remaining = rest
                        , viewStatus = if settled == 0 then Open else if rest == 0 then FullyCleared else PartiallyCleared
                        , settledBy = active
                        , withdrawnSettlements = cancelled
                        , sourceEntry = Journal.entryId e
                        , sourceOrigin = origin e
                        }
        else Nothing
    where
        -- 確定済みの通常仕訳で、会計日が時点以前、かつ時点までに取り消されていないこと
        isOpenAsOf e =
            entryStatus e == Posted
                && entryKind e /= Reversal
                && accountingDate e <= asOf
                && maybe True (\r -> maybe True ((> asOf) . accountingDate) (findEntry r (entries p))) (reversedBy e)

        -- この明細に関わる充当を、時点までに適用されたものに限り、有効なものと取り消されたものに分ける
        settlementsOn line =
            let
                touching =
                    [ ( rec
                      , Settlement
                            (clearingId (recorded rec))
                            other
                            (minor (toMoney (allocatedAmount a)))
                            (appliedOn (recorded rec))
                      )
                    | rec <- sortOn (\r -> (appliedOn (recorded r), clearingId (recorded r))) (Map.elems (clearings p))
                    , appliedOn (recorded rec) <= asOf
                    , a <- allocationList (recorded rec)
                    , Just other <- [counterpartOf line a]
                    ]
            in
                ( [s | (rec, s) <- touching, cancellation rec == Nothing]
                , [WithdrawnSettlement s r (successor rec) | (rec, s) <- touching, Just r <- [cancellation rec]]
                )

        counterpartOf line a
            | origination a == line = Just (resolution a)
            | resolution a == line = Just (origination a)
            | otherwise = Nothing
