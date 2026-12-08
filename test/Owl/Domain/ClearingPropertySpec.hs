{- | 消込の性質テスト（設計書 13.3 P-03, 4.4）。
任意の消込・取消・訂正の列を流し、受理されたものだけを適用した後について次を確かめる。
・書き込み側：有効な充当の合計が当初金額を超えない（INV-006）、履歴（取り消された消込と充当）が失われない。
・書き込み側と読み取り側の整合：イベントから独立に射影した残額が、当初金額 − 書き込み側の有効な充当の合計と常に一致する。
-}
module Owl.Domain.ClearingPropertySpec (spec) where

import Data.Maybe (mapMaybe)
import Test.Hspec
import Test.QuickCheck

import Owl.Domain.Clearing
import Owl.Domain.Event (DomainEvent (..))
import Owl.Domain.Ledger.Journal (LineId)
import Owl.Domain.Shared.Money (minor, toMoney)
import Owl.Query.OpenItemView (OpenItemView (..), emptyOpenItemProjection, findOpenItemView)
import Support.ClearingFixtures
import Support.Fixtures

import Owl.Query.OpenItemView qualified as V


originations, resolutions, allLines :: [LineId]
originations = [debt1M, debtAL, debtBL, debtCL]
resolutions = [pay600L, pay400L, bulkL, over700L]
allLines = originations <> resolutions


ids :: [ClearingId]
ids = map cid [1 .. 6]


-- | 妥当な消込と不正な消込を混ぜる（空虚な成功を防ぐ）。
anyCommand :: Gen ClearingCommand
anyCommand =
    frequency
        [ (4, RecordClearing <$> elements ids <*> input)
        , (2, CancelClearing <$> elements ids <*> pure why)
        , (2, CorrectClearing <$> elements ids <*> elements ids <*> input <*> pure why)
        ]
    where
        input = clearing (day 2027 4 30) <$> resize 3 (listOf1 allocation)
        allocation =
            frequency
                [ (5, alloc <$> elements originations <*> elements resolutions <*> chooseInteger (1, 150000))
                , (1, alloc <$> elements allLines <*> elements allLines <*> chooseInteger (1, 1200000))
                ]


-- | 受理されたコマンドだけを適用する。各段階の書き込み側の状態と、それまでのイベント列を残す。
runAll :: [ClearingCommand] -> ([Bool], [(ClearingState, [ClearingEvent])])
runAll = go emptyClearingState [] [] []
    where
        go _ _ rs hist [] = (reverse rs, reverse hist)
        go s evs rs hist (c : cs) = case runClearing s c of
            Right new ->
                let
                    s' = foldl' applyEvent s new
                    evs' = evs <> new
                in
                    go s' evs' (True : rs) ((s', evs') : hist) cs
            Left _ -> go s evs (False : rs) ((s, evs) : hist) cs


originalOf :: LineId -> Integer
originalOf l = maybe 0 (minor . toMoney . originalAmount) (findOpenItem clearingChart ledger0 l)


-- | 書き込み側：有効な消込がこの明細に充当した合計。
activeAllocated :: ClearingState -> LineId -> Integer
activeAllocated s l =
    sum
        [ minor (toMoney (allocatedAmount a))
        | c <- findActiveClearingsOn l s
        , a <- allocationList c
        , origination a == l || resolution a == l
        ]


writeSideHolds :: ClearingState -> Property
writeSideHolds s = conjoin [counterexample (show l) (activeAllocated s l <= originalOf l) | l <- allLines]


-- | 読み取り側は書き込み側の状態を使わず、イベント列だけから射影する。
readSideAgrees :: ClearingState -> [ClearingEvent] -> Property
readSideAgrees s evs = conjoin (map perLine allLines)
    where
        projection = foldl' V.applyEvent emptyOpenItemProjection (baseEvents <> map ClearingEvent evs)
        perLine l = case findOpenItemView (day 2027 12 31) l projection of
            Nothing -> counterexample ("no view for " <> show l) False
            Just v ->
                counterexample (show l) $
                    remaining v === originalOf l - activeAllocated s l
                        .&&. sum (map V.settledAmount (settledBy v)) === activeAllocated s l


coverAccepted :: [Bool] -> Property -> Property
coverAccepted rs =
    cover 20 (ratio id >= 0.2) "at least 20% accepted"
        . cover 20 (ratio not >= 0.2) "at least 20% rejected"
    where
        ratio p = fromIntegral (length (filter p rs)) / fromIntegral (length rs) :: Double


spec :: Spec
spec = describe "P-03 INV-006 任意の消込・取消・訂正の列の後も、残高と履歴が整合する" $ do
    it "property: active allocations never exceed the original amount (write side)" $
        checkCoverage $
            forAll (listOf1 anyCommand) $ \cmds ->
                let (rs, hist) = runAll cmds in coverAccepted rs (conjoin [writeSideHolds s | (s, _) <- hist])
    it "property: the read model, projected only from events, agrees with the write side at every step" $
        checkCoverage $
            forAll (listOf1 anyCommand) $ \cmds ->
                let (rs, hist) = runAll cmds in coverAccepted rs (conjoin [readSideAgrees s evs | (s, evs) <- hist])
    it "property: history is never lost (a recorded clearing keeps its allocations forever)" $
        property $
            forAll (listOf1 anyCommand) $ \cmds ->
                let
                    states = emptyClearingState : map fst (snd (runAll cmds))
                in
                    conjoin
                        [ counterexample
                            (show i)
                            (fmap allocationList (findClearing i s') === fmap allocationList (findClearing i s))
                        | (s, s') <- zip states (drop 1 states)
                        , i <- mapMaybe (\x -> clearingId <$> findClearing x s) ids
                        ]
