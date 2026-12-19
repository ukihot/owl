{- | 転記の可否を判断するドメインサービス（設計書 6.8.2）。

仕訳が自分自身について満たす規則（貸借一致）は 'validateBalance' としてエンティティが持つ。
ここで扱うのは、仕訳単体では判断できず、科目表・会計期間・帳簿の他の仕訳を読む必要がある規則である。
-}
module Domain.Ledger.PostingService
    ( PostingContext (..)
    , validatePosting
    , validatePostingLines
    , validateNoActiveClearings
    , validateNoActiveAdjustments
    )
where

import Data.Time.Calendar (Day)

import Data.Map.Strict qualified as Map

import Domain.Book.Account
    ( AccountStatus (..)
    , ChartState
    , PostabilityStatus (..)
    , SubaccountRequirement (..)
    , axisRequirements
    , derivePostability
    , findAccount
    , findSubaccount
    , requirementFor
    , subaccountRequirement
    , subaccountStatus
    )
import Domain.Ledger.JournalEntry
import Domain.Management (ManagementState, TagProblem (..), validateLineTags)
import Domain.Management.Tags (Axis (..), AxisRequirement (..), hasAxisValue, tagCustom)
import Domain.Master.Counterparty (CounterpartyState, findCounterpartyProblem)
import Domain.Master.Office (OfficeState)
import Domain.Period.FiscalYear (PeriodLookupResult (..), PeriodStatus (..))
import Domain.Shared.Id (Id, Kind (..))


-- | 転記の検証に必要な他コンテキストの読み取り専用の情報（設計書 4.3 規則3）。
data PostingContext = PostingContext {
    chart :: ChartState
    , findPeriodOf :: Day -> PeriodLookupResult
    , bookStart :: Maybe Day
    , findActiveClearingsOnEntry :: EntryId -> [Id 'KClearing]
    -- ^ 仕訳の明細に充当している有効な消込（J10）。Ledger は Clearing に依存しないため関数として受け取る
    , counterparties :: CounterpartyState
    -- ^ 明細の取引先の参照先（MS4・J13）
    , management :: ManagementState
    -- ^ 分析軸・部門の状態（MG2・MG3・MG7）
    , offices :: OfficeState
    -- ^ 拠点の状態（MG3）
    }


{- | 確定してよいかを、違反をすべて集めて返す（J1〜J5, J7, J11, FR-JNL-013）。
承認済みの重複候補（@acks@）は重複として扱わない。
-}

{- | 有効な消込がある仕訳は取り消せない（J10, FR-CLR-014）。消込も含めて取り消すのは
"Domain.Correction" の判断だけで、単独の取消からは迂回できない。
-}
validateNoActiveClearings :: PostingContext -> EntryId -> [JournalError]
validateNoActiveClearings ctx e = case findActiveClearingsOnEntry ctx e of
    [] -> []
    cs -> [HasActiveClearings e cs]


-- | 有効な差額修正を持つ仕訳は単独で取り消せない（K4, FR-COR-012）。グループごと取り消すのは訂正（'Correct'）だけ。
validateNoActiveAdjustments :: LedgerState -> EntryId -> [JournalError]
validateNoActiveAdjustments ledger e = case activeAdjustments e ledger of
    [] -> []
    adjustments -> [HasActiveAdjustments e adjustments]


validatePosting :: PostingContext -> LedgerState -> JournalEntry -> [EntryId] -> [JournalError]
validatePosting ctx ledger e acks =
    validatePostingLines ctx e
        <> reversalDateViolation
        <> amendmentDateViolation
        <> periodViolation
        <> openingViolation
        <> keyViolation
        <> duplicateViolation
    where
        others = [x | x <- findActiveEntries ledger, entryId x /= entryId e]

        -- 反対仕訳は元仕訳より前の日付にできない（2 つの仕訳の関係）。
        reversalDateViolation = case origin e of
            ReversalOf t _ ->
                [ ReversalBeforeOriginal (accountingDate o)
                | Just o <- [findEntry t ledger]
                , accountingDate e < accountingDate o
                ]
            _ -> []

        -- 訂正・差額修正は元仕訳より前の日付にできない（K7）。
        amendmentDateViolation = case origin e of
            CorrectionOf t _ _ -> beforeRoot t
            AdjustmentOf t _ -> beforeRoot t
            _ -> []
        beforeRoot t =
            [ AmendmentBeforeOriginal (accountingDate o)
            | Just o <- [findEntry t ledger]
            , accountingDate e < accountingDate o
            ]

        periodViolation = case findPeriodOf ctx (accountingDate e) of
            NoFiscalYear -> [OutsideFiscalYears (accountingDate e)]
            InPeriod p Closed -> [PeriodClosed p]
            InPeriod _ Open -> []

        openingViolation
            | entryKind e /= Opening = []
            | otherwise =
                [OpeningNotOnFirstDay (accountingDate e) | Just (accountingDate e) /= bookStart ctx]
                    <> take 1 [OpeningExists (entryId x) | x <- others, entryKind x == Opening]

        keyViolation = case postingKey e of
            Nothing -> []
            Just k -> take 1 [DuplicatePostingKey k (entryId x) | x <- others, postingKey x == Just k]

        duplicateViolation = case origin e of
            Manual _ ->
                let
                    dups = [entryId x | x <- others, hasSameEffect x e, entryId x `notElem` acks]
                in
                    [PossibleDuplicate dups | not (null dups)]
            _ -> []


{- | 明細の科目と補助科目（J4, A3, A9, J13）。

取消（反対仕訳）は元の明細を再現するので、後で無効化した補助科目と、後で必須にした科目の
補助科目のない明細をそのまま受理する（設定を過去の明細に遡及しない）。補助科目の親の一致は常に求める。
-}
validatePostingLines :: PostingContext -> JournalEntry -> [JournalError]
validatePostingLines ctx entry =
    validateBalance entry
        <> concatMap
            ( \l ->
                accountViolation l
                    <> subaccountViolation l
                    <> counterpartyViolation l
                    <> tagViolation l
            )
            (journalLines entry)
    where
        chartState = chart ctx
        counterpartyViolation l =
            [ CounterpartyUnavailableOnLine (lineNo l) c problem
            | not reproduces
            , Just c <- [lineCounterparty l]
            , Just problem <- [findCounterpartyProblem c (counterparties ctx)]
            ]
        reproduces = case origin entry of
            ReversalOf _ _ -> True
            ScheduledReversalOf _ -> True
            _ -> False
        -- MG2・MG3・MG7：必須の軸の欠落、使わない軸への割当、会計日に使えない値。
        -- 取消・取崩しは元の明細を再現するので、後から止めた値・必須化を遡及しない。
        tagViolation l
            | reproduces = []
            | otherwise = requirementViolation <> problemViolation
            where
                tags = lineTags l
                axes =
                    [OfficeAxis, DepartmentAxis]
                        <> map CustomAxis (Map.keys (tagCustom tags))
                        <> maybe
                            []
                            (Map.keys . axisRequirements)
                            (findAccount (lineAccount l) chartState)
                requirementViolation =
                    [ RequiredAxisMissing (lineNo l) axis
                    | axis <- dedup axes
                    , Just account <- [findAccount (lineAccount l) chartState]
                    , requirementFor axis account == AxisRequired
                    , not (hasAxisValue axis tags)
                    ]
                        <> [ AxisNotUsedOnLine (lineNo l) axis
                           | axis <- dedup axes
                           , Just account <- [findAccount (lineAccount l) chartState]
                           , requirementFor axis account == AxisNotUsed
                           , hasAxisValue axis tags
                           ]
                problemViolation =
                    [ case problem of
                        OfficeProblem i -> OfficeUnavailableOnLine (lineNo l) i
                        DepartmentProblem i -> DepartmentUnavailableOnLine (lineNo l) i
                        DimensionValueProblem d v -> DimensionValueUnavailable (lineNo l) d v
                    | problem <-
                        validateLineTags
                            (management ctx)
                            (offices ctx)
                            (accountingDate entry)
                            tags
                    ]
                dedup = Map.keys . Map.fromList . map (,())
        subaccountViolation l = case lineSubaccount l of
            Just s -> case findSubaccount (lineAccount l) s chartState of
                Nothing -> [SubaccountAccountMismatch (lineNo l) s (lineAccount l)]
                Just sub -> [InactiveSubaccountOnLine (lineNo l) s | not reproduces, subaccountStatus sub /= Active]
            Nothing ->
                [ RequiredSubaccountMissing (lineNo l) (lineAccount l)
                | not reproduces
                , fmap subaccountRequirement (findAccount (lineAccount l) chartState) == Just Required
                ]
        accountViolation l = case derivePostability (lineAccount l) chartState of
            Postable -> []
            UnknownAccount -> [UnknownAccountOnLine (lineNo l) (lineAccount l)]
            IsAggregate -> [AggregateAccountOnLine (lineNo l) (lineAccount l)]
            IsInactive -> [InactiveAccountOnLine (lineNo l) (lineAccount l)]
