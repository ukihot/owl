{- | 集約をまたぐ不変条件の性質テスト（J10, FR-CLR-014, INV-003）。
消込・取消・単独の仕訳取消・消込を含む訂正を任意に混ぜた後も、
有効な消込は必ず有効な（取り消されていない）仕訳の明細だけを指している。
-}
module Owl.Domain.CorrectionPropertySpec (spec) where

import Test.Hspec
import Test.QuickCheck

import Owl.Domain.Clearing hiding (decide)
import Owl.Domain.Correction
import Owl.Domain.Ledger.Journal hiding (applyEvent, decide)
import Support.ClearingFixtures
import Support.Fixtures
import Support.LedgerFixtures (eid)

import Owl.Domain.Clearing qualified as C
import Owl.Domain.Ledger.Journal qualified as J


data Step
    = ClearingStep ClearingCommand
    | ReverseAlone EntryId
    | ReverseWithClearingsStep EntryId
    deriving stock Show


entries :: [EntryId]
entries = [je1, payment600, payment400, debtA, debtB, debtC, bulk550, overpay700]


originations, resolutions :: [LineId]
originations = [debt1M, debtAL, debtBL, debtCL]
resolutions = [pay600L, pay400L, bulkL, over700L]


anyStep :: Gen Step
anyStep =
    frequency
        [ (5, ClearingStep <$> (RecordClearing <$> elements (map cid [1 .. 6]) <*> input))
        , (1, ClearingStep <$> (CancelClearing <$> elements (map cid [1 .. 6]) <*> pure why))
        , (2, ReverseAlone <$> elements entries)
        , (2, ReverseWithClearingsStep <$> elements entries)
        ]
    where
        input =
            clearing (day 2027 4 30)
                <$> resize
                    2
                    (listOf1 (alloc <$> elements originations <*> elements resolutions <*> chooseInteger (1, 150000)))


-- | 受理された操作だけを適用する。反対仕訳の識別子は操作ごとに新しくする。
runSteps :: [Step] -> ([Bool], [(LedgerState, ClearingState)])
runSteps = go (ledger0, emptyClearingState) (1000 :: Int) [] []
    where
        go _ _ rs hist [] = (reverse rs, reverse hist)
        go st n rs hist (s : ss) = case step st n s of
            Just st' -> go st' (n + 1) (True : rs) (st' : hist) ss
            Nothing -> go st (n + 1) (False : rs) (st : hist) ss
        step (l, c) n = \case
            ClearingStep cmd ->
                either
                    (const Nothing)
                    (\evs -> Just (l, foldl' C.applyEvent c evs))
                    (C.decide (clearingContextFor correctionCtx l) cmd c)
            ReverseAlone e ->
                either
                    (const Nothing)
                    (\evs -> Just (foldl' J.applyEvent l evs, c))
                    (J.decide (postingContextFor correctionCtx l c) (Reverse e (eid n) (day 2027 4 30) why) l)
            ReverseWithClearingsStep e ->
                either
                    (const Nothing)
                    (\evs -> Just (foldl' J.applyEvent l (journalEvents evs), foldl' C.applyEvent c (clearingEvents evs)))
                    (decideCorrection correctionCtx (ReverseWithClearings e (eid n) (day 2027 4 30) why) l c)


-- | 有効な消込が指す明細は、すべて現在の台帳で有効な未消込明細である。
noClearingOnInactiveLines :: (LedgerState, ClearingState) -> Property
noClearingOnInactiveLines (l, c) =
    conjoin
        [ counterexample (show (clearingId cl, ln')) (findOpenItem clearingChart l ln' /= Nothing)
        | ln' <- originations <> resolutions
        , cl <- findActiveClearingsOn ln' c
        ]


spec :: Spec
spec = describe "J10 INV-003 消込は取り消された仕訳を指さない（集約をまたぐ不変条件）" $
    it "property: after any mix of clearings, reversals and combined corrections" $
        checkCoverage $
            forAll (listOf1 anyStep) $ \steps ->
                let
                    (rs, hist) = runSteps steps
                    ratio p = fromIntegral (length (filter p rs)) / fromIntegral (length rs) :: Double
                    reversedSome = any (\(l, _) -> any (\e -> maybe False ((/= Nothing) . reversedBy) (findEntry e l)) entries) hist
                in
                    cover 20 (ratio id >= 0.2) "at least 20% accepted" $
                        cover 20 (ratio not >= 0.2) "at least 20% rejected" $
                            cover 20 reversedSome "some entry was reversed" $
                                conjoin (map noClearingOnInactiveLines hist)
