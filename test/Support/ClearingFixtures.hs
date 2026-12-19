{- | 消込のテスト用の帳簿（UC-003〜UC-007）。
書き込み側の状態と、読み取り側を組み立てるためのイベント列の両方を用意する。
-}
module Support.ClearingFixtures where

import Data.Time.Calendar (Day)

import Data.Set qualified as Set

import Domain.Book.Account hiding (applyEvent, decide)
import Domain.Clearing
import Domain.Correction (CorrectionContext (..))
import Domain.Event
import Domain.Ledger.Journal hiding (applyEvent, decide)
import Domain.Management (emptyManagement)
import Domain.Master.Counterparty (emptyCounterparties)
import Domain.Master.Office (emptyOffices)
import Query.OpenItemView (OpenItemProjection, emptyOpenItemProjection)
import Support.Fixtures
import Support.LedgerFixtures

import Domain.Book.Account qualified as A
import Domain.Ledger.Journal qualified as J
import Domain.Period.FiscalYear qualified as P
import Query.OpenItemView qualified as V


cid :: Int -> ClearingId
cid n = mkId (300000 + n)


je1
    , payment600
    , payment400
    , debtA
    , debtB
    , debtC
    , bulk550
    , overpay700
    , expense
    , draftJe
    , reversedJe
    , reversalJe
    , receivableJe
    , lateReversedJe
    , lateReversalJe
        :: EntryId
je1 = eid 1
payment600 = eid 2
payment400 = eid 3
debtA = eid 4
debtB = eid 5
debtC = eid 6
bulk550 = eid 7
overpay700 = eid 8
expense = eid 9
draftJe = eid 10
reversedJe = eid 11
reversalJe = eid 12
receivableJe = eid 13
lateReversedJe = eid 14
lateReversalJe = eid 15


-- | 未払金を貸方（発生）とする仕訳
payableOf :: Day -> Integer -> DraftInput
payableOf d n = draft d "未払金の発生" [line equipment Debit n, line payable Credit n]


-- | 未払金を借方（解消）とする支払
paymentOf :: Day -> Integer -> DraftInput
paymentOf d n = draft d "支払" [line payable Debit n, line bank Credit n]


receivable :: AccountId
receivable = aid 1021


-- | 未払金に加えて売掛金（未消込管理）を持つ科目表のコマンド
chartCommands :: [AccountCommand]
chartCommands = standardChart <> [AddAccount receivable ((leaf "1021" currentAssets) {naOpenItem = True})]


journalCommands :: [JournalCommand]
journalCommands =
    posted je1 (payableOf (day 2027 2 10) 1000000)
        <> posted payment600 (paymentOf (day 2027 2 28) 600000)
        <> posted payment400 (paymentOf (day 2027 3 31) 400000)
        <> posted debtA (payableOf (day 2027 3 1) 300000)
        <> posted debtB ((payableOf (day 2027 3 1) 200000) {diDescription = "B"})
        <> posted debtC ((payableOf (day 2027 3 1) 100000) {diDescription = "C"})
        <> posted bulk550 (paymentOf (day 2027 3 10) 550000)
        <> posted overpay700 (paymentOf (day 2027 4 5) 700000)
        <> posted expense (draft (day 2027 2 1) "消耗品" [line supplies Debit 5000, line bank Credit 5000])
        <> [CreateDraft draftJe (payableOf (day 2027 2 15) 50000)]
        <> posted reversedJe ((payableOf (day 2027 2 20) 80000) {diDescription = "誤り"})
        <> [J.Reverse reversedJe reversalJe (day 2027 2 21) why]
        <> posted
            receivableJe
            (draft (day 2027 2 5) "売上" [line receivable Debit 90000, line sales Credit 90000])
        -- 2 月 10 日に発生し、3 月 15 日に取り消された未払金（取消前の時点では有効だった）
        <> posted lateReversedJe ((payableOf (day 2027 2 10) 120000) {diDescription = "後日取消"})
        <> [J.Reverse lateReversedJe lateReversalJe (day 2027 3 15) why]


-- | コマンドを順に判断・適用し、状態と発生したイベントを返す。途中で拒否されたらテスト失敗。
collect :: Show e => (s -> c -> Either e [ev]) -> (s -> ev -> s) -> s -> [c] -> (s, [ev])
collect run step s0 = foldl' go (s0, [])
    where
        go (s, evs) c = case run s c of
            Right new -> (foldl' step s new, evs <> new)
            Left e -> error ("fixture command rejected: " <> show e)


chartAndEvents :: (ChartState, [AccountEvent])
chartAndEvents = collect (\s c -> pure <$> A.decide (const unused) c s) A.applyEvent emptyChart chartCommands


clearingChart :: ChartState
clearingChart = fst chartAndEvents


ledgerAndEvents :: (LedgerState, [JournalEvent])
ledgerAndEvents =
    collect (flip (J.decide ctxOpen {chart = clearingChart})) J.applyEvent emptyLedger journalCommands


ledger0 :: LedgerState
ledger0 = fst ledgerAndEvents


-- | 科目表と台帳を作ったイベント列（消込の前まで）。
baseEvents :: [DomainEvent]
baseEvents = map AccountEvent (snd chartAndEvents) <> map JournalEvent (snd ledgerAndEvents)


-- | 1 月は締め済み。
clearingCtx :: ClearingContext
clearingCtx = clearingCtxClosing [P.PeriodId "2027-01"]


clearingCtxClosing :: [P.PeriodId] -> ClearingContext
clearingCtxClosing closed =
    ClearingContext {
        chartState = clearingChart
        , ledgerState = ledger0
        , findPeriodOfDay = \d -> P.findPeriod (Set.fromList closed) d fy2027
        }


ln :: EntryId -> Int -> LineId
ln = LineId


-- 未払金の発生明細（貸方は 2 行目）と支払明細（借方は 1 行目）
debt1M, debtAL, debtBL, debtCL, pay600L, pay400L, bulkL, over700L :: LineId
debt1M = ln je1 2
debtAL = ln debtA 2
debtBL = ln debtB 2
debtCL = ln debtC 2
pay600L = ln payment600 1
pay400L = ln payment400 1
bulkL = ln bulk550 1
over700L = ln overpay700 1


alloc :: LineId -> LineId -> Integer -> AllocationInput
alloc o r n = AllocationInput {aiOrigination = o, aiResolution = r, aiAmount = pos n}


clearing :: Day -> [AllocationInput] -> ClearingInput
clearing d as = ClearingInput {ciAccount = payable, ciAppliedOn = d, ciAllocations = as, ciMemo = Nothing}


runClearing :: ClearingState -> ClearingCommand -> Either [ClearingError] [ClearingEvent]
runClearing s cmd = decide clearingCtx cmd s


clearingsAndEvents :: [ClearingCommand] -> (ClearingState, [ClearingEvent])
clearingsAndEvents = collect runClearing applyEvent emptyClearingState


-- | 書き込み側：コマンド列を適用した消込の状態。
clearingsFrom :: [ClearingCommand] -> ClearingState
clearingsFrom = fst . clearingsAndEvents


-- | 読み取り側：基礎のイベント列と消込のイベント列から射影した未消込明細。
projectionAfter :: [ClearingCommand] -> OpenItemProjection
projectionAfter cmds =
    foldl'
        V.applyEvent
        emptyOpenItemProjection
        (baseEvents <> map ClearingEvent (snd (clearingsAndEvents cmds)))


-- | 訂正の文脈。1 月は締め済み。
correctionCtx :: CorrectionContext
correctionCtx = correctionCtxClosing [P.PeriodId "2027-01"]


correctionCtxClosing :: [P.PeriodId] -> CorrectionContext
correctionCtxClosing closed =
    CorrectionContext {
        correctionChart = clearingChart
        , correctionPeriodOf = \d -> P.findPeriod (Set.fromList closed) d fy2027
        , correctionBookStart = P.findFirstDay fy2027
        , correctionCounterparties = emptyCounterparties
        , correctionManagement = emptyManagement
        , correctionOffices = emptyOffices
        }
