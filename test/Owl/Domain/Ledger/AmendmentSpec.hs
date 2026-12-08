-- | 仕訳の訂正方式：取消・訂正・差額修正（設計書 6.17.6、K1〜K10）。
module Owl.Domain.Ledger.AmendmentSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec
import Test.QuickCheck (checkCoverage, chooseInteger, cover, forAll, (===))

import Data.Map.Strict qualified as Map

import Owl.Domain.Book.Account hiding (applyEvent, decide)
import Owl.Domain.Counterparty (CounterpartyCommand (RegisterCounterparty))
import Owl.Domain.Ledger.Journal
import Owl.Domain.Period.FiscalYear (PeriodId (..))
import Support.Fixtures
import Support.LedgerFixtures


-- | 判断 n から作る差額修正の下書き。
adjustment :: EntryId -> Int -> DraftInput -> DraftInput
adjustment target n d = d {diOrigin = AdjustmentOf target (decisionId n :| [])}


correction :: EntryId -> Int -> DraftInput -> DraftInput
correction target n d = d {diOrigin = CorrectionOf target why (decisionId n :| [])}


-- | 機材の取得原価を 1,000,000 から 900,000 に直す差額。
less100k :: DraftInput
less100k = draft (day 2027 2 15) "取得原価の差額" [line payable Debit 100000, line equipment Credit 100000]


-- | 正しい内容（900,000）。
right900k :: DraftInput
right900k = draft (day 2027 2 20) "機材の購入（訂正）" [line equipment Debit 900000, line payable Credit 900000]


right850k :: DraftInput
right850k = right900k {diLines = [line equipment Debit 850000, line payable Credit 850000]}


withLedger
    :: Either [JournalError] [JournalEvent] -> LedgerState -> (LedgerState -> Expectation) -> Expectation
withLedger result l verify = either (expectationFailure . ("rejected: " <>) . show) (verify . foldl' applyEvent l) result


-- | 元仕訳と、それに対する差額修正（eid 2）を確定した台帳。
adjusted :: LedgerState
adjusted = given (posted (eid 1) purchase <> [Adjust (eid 2) (adjustment (eid 1) 1 less100k)])


spec :: Spec
spec = do
    describe "K5 K6 FR-COR-011 差額修正" $ do
        it "posts only the difference and keeps the original active"
            $ withLedger
                (whenRun (given (posted (eid 1) purchase)) (Adjust (eid 2) (adjustment (eid 1) 1 less100k)))
                (given (posted (eid 1) purchase))
            $ \l -> do
                (isActive <$> findEntry (eid 1) l) `shouldBe` Just True
                (origin <$> findEntry (eid 2) l) `shouldBe` Just (AdjustmentOf (eid 1) (decisionId 1 :| []))
                (entryStatus <$> findEntry (eid 2) l) `shouldBe` Just Posted
                activeAdjustments (eid 1) l `shouldBe` [eid 2]
                deriveNetByAccount l `shouldBe` Map.fromList [(equipment, 900000), (payable, -900000)]
        it "K5 accepts any number of adjustments to the same root" $
            withLedger (whenRun adjusted (Adjust (eid 3) (adjustment (eid 1) 2 less100k))) adjusted $ \l ->
                activeAdjustments (eid 1) l `shouldBe` [eid 2, eid 3]
        it "K5 rejects an unbalanced adjustment" $
            whenRun
                (given (posted (eid 1) purchase))
                ( Adjust
                    (eid 2)
                    (adjustment (eid 1) 1 less100k {diLines = [line payable Debit 100000, line equipment Credit 99999]})
                )
                `shouldRejectWith` Unbalanced (yen 100000) (yen 99999)
        it "K6 rejects an adjustment of an adjustment" $
            whenRun adjusted (Adjust (eid 3) (adjustment (eid 2) 2 less100k))
                `shouldRejectWith` CannotAmendAdjustment (eid 2)
        it "K1 rejects adjusting a reversed, draft, reversal or unknown entry" $ do
            let
                reversed = given (posted (eid 1) purchase <> [Reverse (eid 1) (eid 2) (day 2027 2 12) why])
            whenRun reversed (Adjust (eid 3) (adjustment (eid 1) 1 less100k))
                `shouldRejectWith` AlreadyReversed (eid 1) (eid 2)
            whenRun reversed (Adjust (eid 3) (adjustment (eid 2) 1 less100k))
                `shouldRejectWith` CannotReverseReversal (eid 2)
            whenRun (given [CreateDraft (eid 1) purchase]) (Adjust (eid 3) (adjustment (eid 1) 1 less100k))
                `shouldRejectWith` NotPosted (eid 1)
            whenRun emptyLedger (Adjust (eid 3) (adjustment (eid 1) 1 less100k))
                `shouldRejectWith` EntryNotFound (eid 1)
        it "K7 rejects an adjustment dated before the original or in a closed period" $ do
            whenRun
                (given (posted (eid 1) purchase))
                (Adjust (eid 2) (adjustment (eid 1) 1 less100k {diDate = day 2027 2 9}))
                `shouldRejectWith` AmendmentBeforeOriginal (day 2027 2 10)
            decide
                (ctxClosing stdChart [PeriodId "2027-02"])
                (Adjust (eid 2) (adjustment (eid 1) 1 less100k {diDate = day 2027 2 28}))
                (givenWith (ctxClosing stdChart []) (posted (eid 1) purchase))
                `shouldRejectWith` PeriodClosed (PeriodId "2027-02")
        it "K10 rejects creating an amendment as an ordinary draft" $ do
            whenRun (given (posted (eid 1) purchase)) (CreateDraft (eid 2) (adjustment (eid 1) 1 less100k))
                `shouldRejectWith` AmendmentOnlyViaCommand
            whenRun (given (posted (eid 1) purchase)) (CreateDraft (eid 2) (correction (eid 1) 1 right900k))
                `shouldRejectWith` AmendmentOnlyViaCommand
        it "rejects an origin that does not match the command" $ do
            whenRun (given (posted (eid 1) purchase)) (Adjust (eid 2) (correction (eid 1) 1 less100k))
                `shouldRejectWith` OriginKindMismatch
            whenRun (given (posted (eid 1) purchase)) (Correct [eid 3] (eid 2) (adjustment (eid 1) 1 right900k))
                `shouldRejectWith` OriginKindMismatch

    describe "K2 K3 FR-COR-011 FR-COR-012 訂正" $ do
        it "K2 reverses the whole group and posts the new entry in one decision"
            $ withLedger
                (whenRun adjusted (Correct [eid 3, eid 4] (eid 5) (correction (eid 1) 2 right850k)))
                adjusted
            $ \l -> do
                (reversedBy <$> findEntry (eid 1) l) `shouldBe` Just (Just (eid 3))
                (reversedBy <$> findEntry (eid 2) l) `shouldBe` Just (Just (eid 4))
                (origin <$> findEntry (eid 3) l) `shouldBe` Just (ReversalOf (eid 1) why)
                (origin <$> findEntry (eid 4) l) `shouldBe` Just (ReversalOf (eid 2) why)
                (origin <$> findEntry (eid 5) l) `shouldBe` Just (CorrectionOf (eid 1) why (decisionId 2 :| []))
                map entryStatus [e | Just e <- map (`findEntry` l) [eid 3, eid 4, eid 5]]
                    `shouldBe` [Posted, Posted, Posted]
                activeAdjustments (eid 1) l `shouldBe` []
                correctedBy (eid 1) l `shouldBe` Just (eid 5)
                deriveNetByAccount l `shouldBe` Map.fromList [(equipment, 850000), (payable, -850000)]
        it "K2 emits all events or none" $
            whenRun
                adjusted
                (Correct [eid 3, eid 4] (eid 5) (correction (eid 1) 2 right900k {diDate = day 2027 1 31}))
                `shouldSatisfy` either (const True) (const False)
        it "names the reversal ids that match the current group" $ do
            correctionGroup (eid 1) adjusted `shouldBe` [eid 1, eid 2]
            whenRun adjusted (Correct [eid 3] (eid 5) (correction (eid 1) 2 right900k))
                `shouldRejectWith` CorrectionGroupMismatch [eid 1, eid 2]
            whenRun adjusted (Correct [eid 3, eid 3] (eid 5) (correction (eid 1) 2 right900k))
                `shouldRejectWith` DuplicateEntryId (eid 3)
            whenRun adjusted (Correct [eid 3, eid 4] (eid 2) (correction (eid 1) 2 right900k))
                `shouldRejectWith` DuplicateEntryId (eid 2)
        it "K3 rejects correcting or reversing a corrected entry, but the new entry can be corrected again" $ do
            let
                corrected = given (posted (eid 1) purchase <> [Correct [eid 2] (eid 3) (correction (eid 1) 1 right900k)])
            whenRun corrected (Correct [eid 4] (eid 5) (correction (eid 1) 2 right900k))
                `shouldRejectWith` AlreadyReversed (eid 1) (eid 2)
            whenRun corrected (Reverse (eid 1) (eid 4) (day 2027 2 21) why)
                `shouldRejectWith` AlreadyReversed (eid 1) (eid 2)
            withLedger
                ( whenRun
                    corrected
                    ( Correct
                        [eid 4]
                        (eid 5)
                        (correction (eid 3) 2 right900k {diLines = [line equipment Debit 800000, line payable Credit 800000]})
                    )
                )
                corrected
                $ \l -> deriveNetByAccount l `shouldBe` Map.fromList [(equipment, 800000), (payable, -800000)]
        it "K6 rejects correcting an adjustment instead of its root" $
            whenRun adjusted (Correct [eid 3] (eid 4) (correction (eid 2) 2 right900k))
                `shouldRejectWith` CannotAmendAdjustment (eid 2)
        it "K7 rejects a correction dated before the original" $
            whenRun
                (given (posted (eid 1) purchase))
                (Correct [eid 2] (eid 3) (correction (eid 1) 1 right900k {diDate = day 2027 2 9}))
                `shouldRejectWith` AmendmentBeforeOriginal (day 2027 2 10)
        it "K8 rejects a correction with the same net effect as the group" $ do
            whenRun
                (given (posted (eid 1) purchase))
                (Correct [eid 2] (eid 3) (correction (eid 1) 1 purchase {diDate = day 2027 2 20}))
                `shouldBe` Left [NoEffectiveChange]
            whenRun adjusted (Correct [eid 3, eid 4] (eid 5) (correction (eid 1) 1 right900k))
                `shouldBe` Left [NoEffectiveChange]
        it "K8 accepts a correction that only changes the counterparty of a line" $
            decide
                ctx {counterparties = counterpartiesFrom [RegisterCounterparty (mkId 41) supplierInput]}
                ( Correct
                    [eid 2]
                    (eid 3)
                    ( correction
                        (eid 1)
                        1
                        purchase
                            { diLines =
                                [line equipment Debit 1000000, (line payable Credit 1000000) {liCounterparty = Just (mkId 41)}]
                            }
                    )
                )
                (given (posted (eid 1) purchase))
                `shouldSatisfy` either (const False) (const True)
        it "K9 J10 rejects a correction while a group member has an active clearing" $ do
            let
                cleared = ctx {findActiveClearingsOnEntry = \e -> [mkId 7 | e == eid 2]}
            decide cleared (Correct [eid 3, eid 4] (eid 5) (correction (eid 1) 2 right900k)) adjusted
                `shouldRejectWith` HasActiveClearings (eid 2) [mkId 7]

    describe "K4 FR-COR-012 取消との関係" $ do
        it "rejects reversing a root with active adjustments alone" $
            whenRun adjusted (Reverse (eid 1) (eid 3) (day 2027 2 20) why)
                `shouldRejectWith` HasActiveAdjustments (eid 1) [eid 2]
        it "accepts reversing the adjustment and then the root" $
            withLedger (whenRun adjusted (Reverse (eid 2) (eid 3) (day 2027 2 20) why)) adjusted $ \l -> do
                activeAdjustments (eid 1) l `shouldBe` []
                whenRun l (Reverse (eid 1) (eid 4) (day 2027 2 20) why)
                    `shouldSatisfy` either (const False) (const True)

    describe "性質：訂正グループの正味の効果（FR-COR-012）" $
        it "the posted ledger equals the new entry after any adjustment and correction" $
            checkCoverage $
                forAll (chooseInteger (899999, 900001)) $ \amount ->
                    cover 30 (amount == 900000) "no effective change" $
                        cover 30 (amount /= 900000) "effective change" $
                            let
                                corrected = right900k {diLines = [line equipment Debit amount, line payable Credit amount]}
                            in
                                case whenRun adjusted (Correct [eid 3, eid 4] (eid 5) (correction (eid 1) 2 corrected)) of
                                    Left errors -> errors === [NoEffectiveChange]
                                    Right events ->
                                        deriveNetByAccount (foldl' applyEvent adjusted events)
                                            === Map.fromList [(equipment, amount), (payable, negate amount)]
