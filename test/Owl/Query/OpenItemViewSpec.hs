{- | 読み取りモデル：未消込明細（設計書 4.4, 6.9）。
答え（残額・状態）だけでなく、根拠（どの消込で・いくら・いつ、取り消された充当と理由、発生原因）を検証する。
-}
module Owl.Query.OpenItemViewSpec (spec) where

import Test.Hspec

import Owl.Domain.Clearing (ClearingCommand (..), OpenItemKind (..))
import Owl.Domain.Ledger.Journal (LineId, Origin (..))
import Owl.Query.OpenItemView
import Support.ClearingFixtures
import Support.Fixtures


viewOf :: Integer -> Int -> Int -> [ClearingCommand] -> LineId -> Maybe OpenItemView
viewOf y m d cmds l = findOpenItemView (day y m d) l (projectionAfter cmds)


expectView :: Maybe OpenItemView -> IO OpenItemView
expectView = maybe (fail "open item view not found") pure


endOfYear :: [ClearingCommand] -> LineId -> Maybe OpenItemView
endOfYear = viewOf 2027 12 31


partial, full :: [ClearingCommand]
partial = [RecordClearing (cid 1) (clearing (day 2027 2 28) [alloc debt1M pay600L 600000])]
full = partial <> [RecordClearing (cid 2) (clearing (day 2027 3 31) [alloc debt1M pay400L 400000])]


spec :: Spec
spec = do
    describe "対象：確定済みで有効な、未消込管理科目の明細だけ" $ do
        it "a payable credit has a view of kind Origination" $
            viewKind <$> endOfYear [] debt1M `shouldBe` Just Origination
        it "a payment debit has a view of kind Resolution" $
            viewKind <$> endOfYear [] pay600L `shouldBe` Just Resolution
        it "a line on a non open-item account has no view" $ endOfYear [] (ln expense 1) `shouldBe` Nothing
        it "a draft line has no view" $ endOfYear [] (ln draftJe 2) `shouldBe` Nothing
        it "a reversed entry's line has no view" $ endOfYear [] (ln reversedJe 2) `shouldBe` Nothing
        it "a reversal entry's line has no view" $ endOfYear [] (ln reversalJe 1) `shouldBe` Nothing
        it "a line dated after the as-of date has no view yet" $
            viewOf 2027 2 9 [] debt1M `shouldBe` Nothing

    describe "FR-HIS-012 FR-OPN-007 後日取り消された仕訳も、取消前の時点では未消込明細だった" $ do
        it "as of 2027-02-28 (before the 3/15 reversal) the item exists with its full amount" $ do
            v <- expectView (viewOf 2027 2 28 [] (ln lateReversedJe 2))
            (viewStatus v, remaining v, sourceEntry v) `shouldBe` (Open, 120000, lateReversedJe)
        it "as of 2027-03-14 (the day before the reversal) it still exists" $
            remaining <$> viewOf 2027 3 14 [] (ln lateReversedJe 2) `shouldBe` Just 120000
        it "as of the reversal date 2027-03-15 it is no longer an open item" $
            viewOf 2027 3 15 [] (ln lateReversedJe 2) `shouldBe` Nothing
        it "the reversal entry's own lines never become open items" $ do
            viewOf 2027 3 15 [] (ln lateReversalJe 2) `shouldBe` Nothing
            viewOf 2027 12 31 [] (ln lateReversalJe 1) `shouldBe` Nothing

    describe "FR-OPN-002 発生原因：元の仕訳とその由来を示す" $ do
        it "points to the source entry and its origin" $ do
            v <- expectView (endOfYear [] debt1M)
            (sourceEntry v, sourceOrigin v) `shouldBe` (je1, Manual why)
        it "carries the account and original amount" $ do
            v <- expectView (endOfYear [] debt1M)
            (viewAccount v, original v) `shouldBe` (payable, 1000000)

    describe "UC-004 UC-005 残額と状態、その根拠（FR-OPN-003, FR-OPN-004, FR-CLR-011）" $ do
        it "untouched: Open, full amount remaining, no settlements" $ do
            v <- expectView (endOfYear [] debt1M)
            (viewStatus v, remaining v, settledBy v) `shouldBe` (Open, 1000000, [])
        it "partial: 400,000 remaining, explained by the 600,000 settlement" $ do
            v <- expectView (endOfYear partial debt1M)
            (viewStatus v, remaining v) `shouldBe` (PartiallyCleared, 400000)
            settledBy v `shouldBe` [Settlement (cid 1) pay600L 600000 (day 2027 2 28)]
        it "full: 0 remaining, explained by both settlements in applied order" $ do
            v <- expectView (endOfYear full debt1M)
            (viewStatus v, remaining v) `shouldBe` (FullyCleared, 0)
            settledBy v
                `shouldBe` [ Settlement (cid 1) pay600L 600000 (day 2027 2 28)
                           , Settlement (cid 2) pay400L 400000 (day 2027 3 31)
                           ]
        it "AC-018 FR-OPN-007 as of 2027-02-28: 400,000 remaining, and only the first settlement is shown" $ do
            v <- expectView (viewOf 2027 2 28 full debt1M)
            (remaining v, settledBy v) `shouldBe` (400000, [Settlement (cid 1) pay600L 600000 (day 2027 2 28)])
        it "FR-GRP-010 a settlement applied later is not shown as if it existed earlier" $ do
            v <- expectView (viewOf 2027 2 27 full debt1M)
            (remaining v, settledBy v) `shouldBe` (1000000, [])
        it "the payment side explains which debt it settled" $ do
            v <- expectView (endOfYear full pay600L)
            (remaining v, settledBy v) `shouldBe` (0, [Settlement (cid 1) debt1M 600000 (day 2027 2 28)])

    describe "UC-006 一括決済と未充当額（FR-CLR-003, FR-CLR-007）" $ do
        let
            bulk =
                [ RecordClearing
                    (cid 1)
                    ( clearing
                        (day 2027 3 10)
                        [alloc debtAL bulkL 300000, alloc debtBL bulkL 200000, alloc debtCL bulkL 50000]
                    )
                ]
        it "the payment lists all three debts it was allocated to" $ do
            v <- expectView (endOfYear bulk bulkL)
            (remaining v, map counterpart (settledBy v), map settledAmount (settledBy v))
                `shouldBe` (0, [debtAL, debtBL, debtCL], [300000, 200000, 50000])
        it "each debt explains its own remaining" $
            map (fmap remaining . endOfYear bulk) [debtAL, debtBL, debtCL]
                `shouldBe` [Just 0, Just 0, Just 50000]
        it "an overpayment keeps its unapplied amount and stays partially cleared" $ do
            v <-
                expectView
                    (endOfYear [RecordClearing (cid 1) (clearing (day 2027 4 5) [alloc debtCL over700L 100000])] over700L)
            (viewStatus v, remaining v) `shouldBe` (PartiallyCleared, 600000)

    describe "取消・訂正の経緯を失わない（FR-CLR-009, FR-CLR-010, UC-007, AC-019）" $ do
        let
            cancelled = partial <> [CancelClearing (cid 1) (reason "別の債務への支払")]
            wrong = [RecordClearing (cid 1) (clearing (day 2027 3 10) [alloc debtAL bulkL 300000])]
            corrected =
                wrong
                    <> [ CorrectClearing
                            (cid 1)
                            (cid 2)
                            (clearing (day 2027 3 10) [alloc debtBL bulkL 200000])
                            (reason "誤った債務")
                       ]
        it "after cancellation the amount is restored and the withdrawn settlement is shown with its reason" $ do
            v <- expectView (endOfYear cancelled debt1M)
            (viewStatus v, remaining v, settledBy v) `shouldBe` (Open, 1000000, [])
            withdrawnSettlements v
                `shouldBe` [ WithdrawnSettlement (Settlement (cid 1) pay600L 600000 (day 2027 2 28)) (reason "別の債務への支払") Nothing
                           ]
        it "the payment side also shows the withdrawn settlement" $ do
            v <- expectView (endOfYear cancelled pay600L)
            (remaining v, map (counterpart . withdrawn) (withdrawnSettlements v)) `shouldBe` (600000, [debt1M])
        it "after correction the wrong debt shows the withdrawal and which clearing replaced it" $ do
            v <- expectView (endOfYear corrected debtAL)
            (remaining v, settledBy v) `shouldBe` (300000, [])
            withdrawnSettlements v
                `shouldBe` [ WithdrawnSettlement
                                (Settlement (cid 1) bulkL 300000 (day 2027 3 10))
                                (reason "誤った債務")
                                (Just (cid 2))
                           ]
        it "after correction the right debt is settled by the new clearing" $ do
            v <- expectView (endOfYear corrected debtBL)
            (remaining v, settledBy v, withdrawnSettlements v)
                `shouldBe` (0, [Settlement (cid 2) bulkL 200000 (day 2027 3 10)], [])
        it "AC-020 the payment is counted once: 300,000 withdrawn, 200,000 settled, 350,000 unapplied" $ do
            v <- expectView (endOfYear corrected bulkL)
            ( remaining v
                , map settledAmount (settledBy v)
                , map (settledAmount . withdrawn) (withdrawnSettlements v)
                )
                `shouldBe` (350000, [200000], [300000])
