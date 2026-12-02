{- | 消込の書き込み側（設計書 6.9）。受理・拒否の判断、発生するイベント、集約の不変条件だけを検証する。
残額・決済状態・決済の経緯の説明は読み取り側（"Owl.Query.OpenItemViewSpec"）で検証する（設計書 4.4）。
-}
module Owl.Domain.ClearingSpec (spec) where

import Test.Hspec

import Owl.Domain.Clearing
import Owl.Domain.Period.FiscalYear (PeriodId (..))
import Owl.Domain.Shared.Money (minor, toMoney)
import Support.ClearingFixtures
import Support.Fixtures


expectClearing :: ClearingId -> ClearingState -> IO Clearing
expectClearing i s = maybe (fail ("clearing not found: " <> show i)) pure (findClearing i s)


spec :: Spec
spec = do
    describe "OpenItem：確定済みで有効な、未消込管理科目の明細だけが消込の対象になる（FR-OPN-001）" $ do
        let
            item = findOpenItem clearingChart ledger0
        it "a credit on a payable is an origination item" $
            itemKind <$> item debt1M `shouldBe` Just Origination
        it "a debit on a payable is a resolution item" $
            itemKind <$> item pay600L `shouldBe` Just Resolution
        it "a debit on a receivable is an origination item" $
            itemKind <$> item (ln receivableJe 1) `shouldBe` Just Origination
        it "keeps the original amount, date and account" $
            (\i -> (minor (toMoney (originalAmount i)), itemDate i, itemAccount i)) <$> item debt1M
                `shouldBe` Just (1000000, day 2027 2 10, payable)
        it "a line on a non open-item account is not an open item" $ item (ln expense 1) `shouldBe` Nothing
        it "a draft line is not an open item" $ item (ln draftJe 2) `shouldBe` Nothing
        it "lines of a reversed entry are not open items" $ item (ln reversedJe 2) `shouldBe` Nothing
        it "lines of a reversal entry are not open items" $ item (ln reversalJe 1) `shouldBe` Nothing
        it "an unknown line is not an open item" $ item (ln je1 9) `shouldBe` Nothing

    describe "RecordClearing 正常系（UC-004〜006）" $ do
        it "UC-004 records a partial settlement as one event" $
            runClearing
                emptyClearingState
                (RecordClearing (cid 1) (clearing (day 2027 2 28) [alloc debt1M pay600L 600000]))
                `shouldSatisfy` \case
                    Right [ClearingRecorded c] -> clearingId c == cid 1 && clearingStatus c == Active && replaces c == Nothing
                    _ -> False
        it "UC-005 accepts the second settlement up to the remaining amount" $
            shouldAccept $
                runClearing
                    (clearingsFrom [RecordClearing (cid 1) (clearing (day 2027 2 28) [alloc debt1M pay600L 600000])])
                    (RecordClearing (cid 2) (clearing (day 2027 3 31) [alloc debt1M pay400L 400000]))
        it "UC-006 accepts one payment allocated to three debts" $
            shouldAccept $
                runClearing
                    emptyClearingState
                    ( RecordClearing
                        (cid 1)
                        ( clearing
                            (day 2027 3 10)
                            [alloc debtAL bulkL 300000, alloc debtBL bulkL 200000, alloc debtCL bulkL 50000]
                        )
                    )
        it "FR-CLR-007 accepts leaving part of a payment unapplied" $
            shouldAccept
                ( runClearing
                    emptyClearingState
                    (RecordClearing (cid 1) (clearing (day 2027 4 5) [alloc debtCL over700L 100000]))
                )
        it "keeps every allocation inside the root, in the given order" $ do
            c <-
                expectClearing
                    (cid 1)
                    ( clearingsFrom
                        [ RecordClearing
                            (cid 1)
                            (clearing (day 2027 3 10) [alloc debtAL bulkL 300000, alloc debtBL bulkL 200000])
                        ]
                    )
            map (\a -> (origination a, resolution a, minor (toMoney (allocatedAmount a)))) (allocationList c)
                `shouldBe` [(debtAL, bulkL, 300000), (debtBL, bulkL, 200000)]

    describe "C2 INV-006 過剰消込の防止（FR-CLR-006, AC-014）" $ do
        let
            s1 = clearingsFrom [RecordClearing (cid 1) (clearing (day 2027 2 28) [alloc debt1M pay600L 600000])]
            s2 =
                clearingsFrom
                    [ RecordClearing (cid 1) (clearing (day 2027 2 28) [alloc debt1M pay600L 600000])
                    , RecordClearing (cid 2) (clearing (day 2027 3 31) [alloc debt1M pay400L 400000])
                    ]
        it "AC-014 rejects allocating more than the payment (600,000 > 550,000)" $
            runClearing
                emptyClearingState
                ( RecordClearing
                    (cid 1)
                    ( clearing
                        (day 2027 3 10)
                        [alloc debtAL bulkL 300000, alloc debtBL bulkL 200000, alloc debtCL bulkL 100000]
                    )
                )
                `shouldRejectWith` OverClearing bulkL 550000 600000
        it "rejects clearing more than the origination's remaining across clearings" $
            runClearing s1 (RecordClearing (cid 2) (clearing (day 2027 4 5) [alloc debt1M over700L 400001]))
                `shouldRejectWith` OverClearing debt1M 400000 400001
        it "rejects any further clearing of a fully settled item" $
            runClearing s2 (RecordClearing (cid 3) (clearing (day 2027 4 5) [alloc debt1M over700L 1]))
                `shouldRejectWith` OverClearing debt1M 0 1
        it "rejects clearing more than the resolution's remaining across clearings" $
            runClearing s1 (RecordClearing (cid 2) (clearing (day 2027 3 1) [alloc debtAL pay600L 1]))
                `shouldRejectWith` OverClearing pay600L 0 1
        it "sums several allocations on the same line within one clearing" $
            runClearing
                emptyClearingState
                ( RecordClearing
                    (cid 1)
                    (clearing (day 2027 4 5) [alloc debtAL over700L 200000, alloc debtAL bulkL 100001])
                )
                `shouldRejectWith` OverClearing debtAL 300000 300001
        it
            "rejects a retroactive clearing that exceeds the limit given a later clearing (dates do not matter for the limit)"
            $ runClearing s2 (RecordClearing (cid 3) (clearing (day 2027 2 28) [alloc debt1M over700L 1]))
                `shouldRejectWith` OverClearing debt1M 0 1
        it "rejects a retroactive clearing that would exceed the limit together with a later clearing" $
            runClearing
                (clearingsFrom [RecordClearing (cid 1) (clearing (day 2027 3 31) [alloc debt1M pay400L 400000])])
                (RecordClearing (cid 2) (clearing (day 2027 2 28) [alloc debt1M pay600L 600001]))
                `shouldRejectWith` OverClearing debt1M 600000 600001
        it "accepts exactly the remaining amount" $
            shouldAccept
                (runClearing s1 (RecordClearing (cid 2) (clearing (day 2027 3 31) [alloc debt1M pay400L 400000])))
        it "a cancelled clearing no longer counts toward the limit" $
            shouldAccept $
                runClearing
                    ( clearingsFrom
                        [ RecordClearing (cid 1) (clearing (day 2027 2 28) [alloc debt1M pay600L 600000])
                        , CancelClearing (cid 1) why
                        ]
                    )
                    (RecordClearing (cid 2) (clearing (day 2027 4 5) [alloc debt1M over700L 700000]))

    describe "C1 FR-TRC-007 会計上成立しない関係の拒否" $ do
        let
            rec' as = runClearing emptyClearingState (RecordClearing (cid 1) (clearing (day 2027 4 5) as))
        it "rejects a line that is not an open item (expense account)" $
            rec' [alloc (ln expense 1) over700L 1] `shouldRejectWith` NotOpenItem (ln expense 1)
        it "rejects a draft line" $
            rec' [alloc (ln draftJe 2) over700L 1] `shouldRejectWith` NotOpenItem (ln draftJe 2)
        it "rejects a line of a reversed entry" $
            rec' [alloc (ln reversedJe 2) over700L 1] `shouldRejectWith` NotOpenItem (ln reversedJe 2)
        it "rejects a line of a reversal entry" $
            rec' [alloc debtAL (ln reversalJe 1) 1] `shouldRejectWith` NotOpenItem (ln reversalJe 1)
        it "rejects an unknown line" $
            rec' [alloc (ln je1 9) over700L 1] `shouldRejectWith` NotOpenItem (ln je1 9)
        it "FR-CLR-015 rejects a line on another open-item account" $
            rec' [alloc (ln receivableJe 1) over700L 1] `shouldRejectWith` WrongAccount (ln receivableJe 1)
        it "rejects a resolution line in the origination slot" $
            rec' [alloc pay600L over700L 1] `shouldRejectWith` WrongKind pay600L Origination
        it "rejects an origination line in the resolution slot" $
            rec' [alloc debtAL debtBL 1] `shouldRejectWith` WrongKind debtBL Resolution
        it "rejects a clearing account that is not managed as open items" $
            runClearing
                emptyClearingState
                (RecordClearing (cid 1) (clearing (day 2027 4 5) [alloc debtAL over700L 1]) {ciAccount = supplies})
                `shouldRejectWith` NotOpenItemAccount supplies
        it "3.5 reports every cross-aggregate violation at once" $
            rec' [alloc (ln expense 1) over700L 1, alloc pay600L over700L 1]
                `shouldBe` Left [NotOpenItem (ln expense 1), WrongKind pay600L Origination]

    describe "C3 C4 適用日" $ do
        it "C3 rejects an applied date before the origination" $
            runClearing
                emptyClearingState
                (RecordClearing (cid 1) (clearing (day 2027 2 27) [alloc debtAL pay600L 1]))
                `shouldRejectWith` AppliedBeforeLine debtAL (day 2027 3 1)
        it "C3 rejects an applied date before the resolution" $
            runClearing
                emptyClearingState
                (RecordClearing (cid 1) (clearing (day 2027 3 5) [alloc debtAL bulkL 1]))
                `shouldRejectWith` AppliedBeforeLine bulkL (day 2027 3 10)
        it "C4 rejects an applied date in a closed period" $
            decide
                (clearingCtxClosing [PeriodId "2027-03"])
                (RecordClearing (cid 1) (clearing (day 2027 3 31) [alloc debt1M pay400L 1]))
                emptyClearingState
                `shouldRejectWith` AppliedInClosedPeriod (PeriodId "2027-03")
        it "C4 rejects an applied date outside every fiscal year" $
            runClearing
                emptyClearingState
                (RecordClearing (cid 1) (clearing (day 2028 1 5) [alloc debt1M pay400L 1]))
                `shouldRejectWith` AppliedOutsideFiscalYears (day 2028 1 5)

    -- 充当金額が正であることは 'AllocationInput' の 'Positive' 型が保証する（0 や負の金額は作れない）。
    -- 'Positive' の検証は MoneySpec にあるため、ここでは重ねて検証しない。
    describe "集約ルート（Clearing）自身の規則" $ do
        let
            rec' as = runClearing emptyClearingState (RecordClearing (cid 1) (clearing (day 2027 4 5) as))
        it "rejects a clearing without allocations" $ rec' [] `shouldRejectWith` NoAllocations
        it "rejects the same line on both sides" $
            rec' [alloc debtAL debtAL 1] `shouldRejectWith` SameLineOnBothSides debtAL
        it "rejects the same pair twice in one clearing" $
            rec' [alloc debtAL over700L 1, alloc debtAL over700L 2]
                `shouldRejectWith` DuplicatePair debtAL over700L
        it "rejects a duplicate clearing id" $
            runClearing
                (clearingsFrom [RecordClearing (cid 1) (clearing (day 2027 2 28) [alloc debt1M pay600L 1])])
                (RecordClearing (cid 1) (clearing (day 2027 2 28) [alloc debt1M pay600L 1]))
                `shouldRejectWith` DuplicateClearingId (cid 1)
        it "the root's own rules are checked before rules that read other aggregates" $
            rec' [alloc (ln expense 1) pay600L 700000, alloc debtAL debtAL 1]
                `shouldBe` Left [SameLineOnBothSides debtAL]

    describe "取消（FR-CLR-009, C5）：履歴を残し、仕訳を変えない" $ do
        let
            s1 = clearingsFrom [RecordClearing (cid 1) (clearing (day 2027 2 28) [alloc debt1M pay600L 600000])]
            s2 =
                clearingsFrom
                    [ RecordClearing (cid 1) (clearing (day 2027 2 28) [alloc debt1M pay600L 600000])
                    , CancelClearing (cid 1) (reason "別の債務への支払")
                    ]
        it "FR-CLR-013 emits only a clearing event (no journal is touched)" $
            runClearing s1 (CancelClearing (cid 1) why) `shouldBe` Right [ClearingCancelled (cid 1) why]
        it "keeps the cancelled clearing with its allocations unchanged and the reason" $ do
            before' <- expectClearing (cid 1) s1
            c <- expectClearing (cid 1) s2
            clearingStatus c `shouldBe` Cancelled (reason "別の債務への支払")
            allocationList c `shouldBe` allocationList before'
            (clearingAccount c, appliedOn c) `shouldBe` (clearingAccount before', appliedOn before')
        it "a cancelled clearing is no longer active on its lines" $
            map clearingId (findActiveClearingsOn debt1M s2) `shouldBe` []
        it "rejects cancelling an unknown clearing" $
            runClearing s1 (CancelClearing (cid 9) why) `shouldRejectWith` ClearingNotFound (cid 9)
        it "rejects cancelling twice" $
            runClearing s2 (CancelClearing (cid 1) why) `shouldRejectWith` AlreadyCancelled (cid 1)
        it "C4 rejects cancelling a clearing applied in a closed period" $
            decide (clearingCtxClosing [PeriodId "2027-02"]) (CancelClearing (cid 1) why) s1
                `shouldRejectWith` AppliedInClosedPeriod (PeriodId "2027-02")

    describe "訂正（UC-007, FR-CLR-010, C6, AC-019, AC-020）" $ do
        let
            wrong = clearingsFrom [RecordClearing (cid 1) (clearing (day 2027 3 10) [alloc debtAL bulkL 300000])]
            fixed = clearing (day 2027 3 10) [alloc debtBL bulkL 200000]
            corrected =
                clearingsFrom
                    [ RecordClearing (cid 1) (clearing (day 2027 3 10) [alloc debtAL bulkL 300000])
                    , CorrectClearing (cid 1) (cid 2) fixed (reason "誤った債務")
                    ]
        it "cancels the old clearing and records the new one in one decision" $
            runClearing wrong (CorrectClearing (cid 1) (cid 2) fixed (reason "誤った債務")) `shouldSatisfy` \case
                Right [ClearingCancelled i r, ClearingRecorded c] -> i == cid 1 && r == reason "誤った債務" && clearingId c == cid 2 && replaces c == Just (cid 1)
                _ -> False
        it "keeps the old clearing as history with its allocations and reason" $ do
            old <- expectClearing (cid 1) corrected
            clearingStatus old `shouldBe` Cancelled (reason "誤った債務")
            map origination (allocationList old) `shouldBe` [debtAL]
        it "the freed amount of the old clearing can be reused by the new one" $
            shouldAccept
                ( runClearing
                    wrong
                    ( CorrectClearing
                        (cid 1)
                        (cid 2)
                        ( clearing
                            (day 2027 3 10)
                            [alloc debtBL bulkL 200000, alloc debtCL bulkL 100000, alloc debtAL bulkL 250000]
                        )
                        why
                    )
                )
        it "rejects correcting a cancelled clearing" $
            runClearing corrected (CorrectClearing (cid 1) (cid 3) fixed why)
                `shouldRejectWith` AlreadyCancelled (cid 1)
        it "rejects the whole correction when the new clearing is invalid (the old one stays active)" $ do
            runClearing
                wrong
                (CorrectClearing (cid 1) (cid 2) (clearing (day 2027 3 10) [alloc debtBL bulkL 999999]) why)
                `shouldRejectWith` OverClearing debtBL 200000 999999
            map clearingId (findActiveClearingsOn debtAL wrong) `shouldBe` [cid 1]
        it "rejects reusing an existing id for the new clearing" $
            runClearing wrong (CorrectClearing (cid 1) (cid 1) fixed why)
                `shouldRejectWith` DuplicateClearingId (cid 1)
        it "rejects correcting an unknown clearing" $
            runClearing wrong (CorrectClearing (cid 9) (cid 2) fixed why)
                `shouldRejectWith` ClearingNotFound (cid 9)
        it "C4 rejects a correction whose new applied date is in a closed period (the old one is open)" $
            decide
                (clearingCtxClosing [PeriodId "2027-02"])
                (CorrectClearing (cid 1) (cid 2) (clearing (day 2027 2 28) [alloc debt1M pay600L 1]) why)
                wrong
                `shouldRejectWith` AppliedInClosedPeriod (PeriodId "2027-02")
        it "C4 rejects correcting a clearing applied in a closed period" $
            decide
                (clearingCtxClosing [PeriodId "2027-03"])
                (CorrectClearing (cid 1) (cid 2) (clearing (day 2027 4 5) [alloc debtBL over700L 1]) why)
                wrong
                `shouldRejectWith` AppliedInClosedPeriod (PeriodId "2027-03")
