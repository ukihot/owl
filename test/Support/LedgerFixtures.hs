-- | 仕訳集約のテスト用の文脈と操作。
module Support.LedgerFixtures where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.Set qualified as Set

import Domain.Book.Account hiding (applyEvent, decide)
import Domain.Ledger.Journal
import Domain.Management (ManagementState, emptyManagement)
import Domain.Management.Tags (emptyLineTags)
import Domain.Master.Counterparty (emptyCounterparties)
import Domain.Master.Office (OfficeState, emptyOffices)
import Domain.Shared.Id
import Support.Fixtures

import Domain.Period.FiscalYear qualified as P


eid :: Int -> EntryId
eid n = mkId (100000 + n)


decisionId :: Int -> Id 'KDecision
decisionId n = mkId (200000 + n)


fy2027 :: P.FiscalYearState
fy2027 =
    either
        (error . show)
        (P.applyEvent P.emptyYears)
        (P.decide (P.AddFiscalYear (day 2027 1 1) (day 2027 12 31)) P.emptyYears)


-- | 2027 年度。1 月は締め済み。
ctxWith :: ChartState -> PostingContext
ctxWith c = ctxClosing c [P.PeriodId "2027-01"]


ctxClosing :: ChartState -> [P.PeriodId] -> PostingContext
ctxClosing c closed =
    PostingContext {
        chart = c
        , findPeriodOf = \d -> P.findPeriod (Set.fromList closed) d fy2027
        , bookStart = P.findFirstDay fy2027
        , findActiveClearingsOnEntry = const []
        , counterparties = emptyCounterparties
        , management = emptyManagement
        , offices = emptyOffices
        }


ctxWithManagement :: ManagementState -> OfficeState -> ChartState -> PostingContext
ctxWithManagement managementState officeState chartState =
    (ctxWith chartState) {management = managementState, offices = officeState}


-- | 締め済み期間のない文脈（期首仕訳の検証用）。
ctxOpen :: PostingContext
ctxOpen = ctxClosing stdChart []


ctx :: PostingContext
ctx = ctxWith stdChart


line :: AccountId -> Side -> Integer -> LineInput
line a s n =
    LineInput {
        liAccount = a
        , liSubaccount = Nothing
        , liSide = s
        , liAmount = pos n
        , liCounterparty = Nothing
        , liDueDate = Nothing
        , liMemo = Nothing
        , liResource = Nothing
        , liTags = emptyLineTags
        }


draft :: Day -> Text -> [LineInput] -> DraftInput
draft d t ls =
    DraftInput {
        diKind = Regular
        , diDate = d
        , diDescription = t
        , diLines = ls
        , diOrigin = Manual why
        , diPostingKey = Nothing
        , diReversal = Nothing
        }


-- | 機材 1,000,000 円の後払い購入（UC-003）。2 月なので転記可能。
purchase :: DraftInput
purchase = draft (day 2027 2 10) "機材の購入" [line equipment Debit 1000000, line payable Credit 1000000]


fromDecision :: Int -> Text -> DraftInput -> DraftInput
fromDecision n key d = d {diOrigin = FromDecisions (pure (decisionId n)), diPostingKey = Just (PostingKey key)}


-- | コマンド列を順に適用した台帳。途中で拒否されたらテスト失敗。
givenWith :: PostingContext -> [JournalCommand] -> LedgerState
givenWith c = foldl' step emptyLedger
    where
        step l cmd = either (error . ("fixture rejected: " <>) . show) (foldl' applyEvent l) (decide c cmd l)


given :: [JournalCommand] -> LedgerState
given = givenWith ctx


whenRun :: LedgerState -> JournalCommand -> Either [JournalError] [JournalEvent]
whenRun l cmd = decide ctx cmd l


-- | 下書き作成と転記を済ませた状態。
posted :: EntryId -> DraftInput -> [JournalCommand]
posted i d = [CreateDraft i d, Post i []]
