{- | 集約をまたぐ訂正（設計書 6.9.5, J10, FR-CLR-014）。
有効な消込がある仕訳は単独では取り消せず、利用者が明示したときだけ消込の取消と仕訳の取消を一つの判断で行う。
-}
module Owl.Domain.CorrectionSpec (spec) where

import Test.Hspec

import Owl.Domain.Clearing hiding (decide)
import Owl.Domain.Correction
import Owl.Domain.Ledger.Journal hiding (applyEvent, decide)
import Owl.Domain.Period.FiscalYear (PeriodId (..))
import Owl.Domain.Shared.Reason (Reason)
import Support.ClearingFixtures
import Support.Fixtures
import Support.LedgerFixtures (eid)

import Owl.Domain.Clearing qualified as C
import Owl.Domain.Ledger.Journal qualified as J


-- | 消込の状態を作り、その状態に対する訂正の判断を返す。
correct :: [ClearingCommand] -> CorrectionCommand -> Either [CorrectionError] CorrectionEvents
correct cmds cmd = decideCorrection correctionCtx cmd ledger0 (clearingsFrom cmds)


-- | 単独の取消。消込の状態から作った文脈で仕訳の decide を呼ぶ（アプリケーション層の経路と同じ）。
reverseAlone :: [ClearingCommand] -> EntryId -> Either [JournalError] [JournalEvent]
reverseAlone cmds e =
    J.decide
        (postingContextFor correctionCtx ledger0 (clearingsFrom cmds))
        (Reverse e (eid 90) (day 2027 4 30) why)
        ledger0


-- | 訂正の結果を両方の状態に適用する。
applied :: [ClearingCommand] -> CorrectionEvents -> (LedgerState, ClearingState)
applied cmds evs =
    ( foldl' J.applyEvent ledger0 (journalEvents evs)
    , foldl' C.applyEvent (clearingsFrom cmds) (clearingEvents evs)
    )


partial, full, bulk :: [ClearingCommand]
partial = [RecordClearing (cid 1) (clearing (day 2027 2 28) [alloc debt1M pay600L 600000])]
full = partial <> [RecordClearing (cid 2) (clearing (day 2027 3 31) [alloc debt1M pay400L 400000])]
bulk =
    [ RecordClearing
        (cid 1)
        (clearing (day 2027 3 10) [alloc debtAL bulkL 300000, alloc debtBL bulkL 200000])
    ]


reverseJe1 :: Reason -> CorrectionCommand
reverseJe1 = ReverseWithClearings je1 (eid 90) (day 2027 4 30)


spec :: Spec
spec = do
    describe "J10 単独の取消は、有効な消込を迂回できない" $ do
        it "J10-01 an entry without clearings can be reversed alone" $
            shouldAccept (reverseAlone [] je1)
        it "J10-02 an entry with an active clearing cannot be reversed alone" $
            reverseAlone partial je1 `shouldRejectWith` HasActiveClearings je1 [cid 1]
        it "J10-02 every active clearing on the entry is reported" $
            reverseAlone full je1 `shouldRejectWith` HasActiveClearings je1 [cid 1, cid 2]
        it "J10-02 a clearing on the payment side also blocks reversing the payment" $
            reverseAlone partial payment600 `shouldRejectWith` HasActiveClearings payment600 [cid 1]
        it "J10-03 a cancelled clearing does not block reversal" $
            shouldAccept (reverseAlone (partial <> [CancelClearing (cid 1) why]) je1)
        it "J10-02 a clearing on another entry does not block reversal" $
            shouldAccept (reverseAlone bulk je1)

    describe "J10-04 J10-05 消込の取消と仕訳の取消を一つの判断で行う" $ do
        it "cancels every active clearing on the entry, then reverses it" $
            correct full (reverseJe1 (reason "誤った仕訳")) `shouldSatisfy` \case
                Right evs ->
                    clearingEvents evs
                        == [ClearingCancelled (cid 1) (reason "誤った仕訳"), ClearingCancelled (cid 2) (reason "誤った仕訳")]
                        && map journalEventEntry (journalEvents evs) == [eid 90, eid 90]
                Left _ -> False
        it "works with no clearing at all (it is just a reversal)" $
            fmap clearingEvents (correct [] (reverseJe1 why)) `shouldBe` Right []
        it "skips clearings that are already cancelled" $
            fmap clearingEvents (correct (full <> [CancelClearing (cid 1) why]) (reverseJe1 why))
                `shouldBe` Right [ClearingCancelled (cid 2) why]

    describe "J10-06 J10-07 J10-08 一つでも失敗すれば何も起こさない" $ do
        it "J10-06 J10-08 a clearing applied in a closed period blocks the whole correction" $
            decideCorrection
                (correctionCtxClosing [PeriodId "2027-02"])
                (reverseJe1 why)
                ledger0
                (clearingsFrom full)
                `shouldRejectWith` ClearingRejected (cid 1) [AppliedInClosedPeriod (PeriodId "2027-02")]
        it "J10-07 J10-08 a reversal dated in a closed period cancels no clearing" $
            decideCorrection
                (correctionCtxClosing [PeriodId "2027-04"])
                (reverseJe1 why)
                ledger0
                (clearingsFrom full)
                `shouldRejectWith` JournalRejected [PeriodClosed (PeriodId "2027-04")]
        it "J10-07 a reversal dated before the original cancels no clearing" $
            correct full (ReverseWithClearings je1 (eid 90) (day 2027 2 1) why)
                `shouldRejectWith` JournalRejected [ReversalBeforeOriginal (day 2027 2 10)]
        it "J10-07 an already reversed entry cancels no clearing" $
            decideCorrection
                correctionCtx
                (ReverseWithClearings reversedJe (eid 90) (day 2027 4 30) why)
                ledger0
                emptyClearingState
                `shouldRejectWith` JournalRejected [AlreadyReversed reversedJe reversalJe]
        it "an unknown entry is rejected" $
            correct [] (ReverseWithClearings (eid 999) (eid 90) (day 2027 4 30) why)
                `shouldRejectWith` JournalRejected [EntryNotFound (eid 999)]

    describe "J10-09 元の仕訳・消込・理由が保持される" $ do
        let
            afterCorrection = do
                evs <- either (fail . show) pure (correct full (reverseJe1 (reason "誤った仕訳")))
                pure (applied full evs)
        it "the original entry stays, linked to its reversal" $ do
            (ledger, _) <- afterCorrection
            reversedBy <$> findEntry je1 ledger `shouldBe` Just (Just (eid 90))
        it "the reversal carries the reason" $ do
            (ledger, _) <- afterCorrection
            origin <$> findEntry (eid 90) ledger `shouldBe` Just (ReversalOf je1 (reason "誤った仕訳"))
        it "the cancelled clearings keep their allocations and carry the same reason" $ do
            (_, clearings) <- afterCorrection
            clearingStatus <$> findClearing (cid 1) clearings `shouldBe` Just (Cancelled (reason "誤った仕訳"))
            clearingStatus <$> findClearing (cid 2) clearings `shouldBe` Just (Cancelled (reason "誤った仕訳"))
            fmap (map origination . allocationList) (findClearing (cid 2) clearings) `shouldBe` Just [debt1M]
        it "after the correction no active clearing remains on the reversed entry" $ do
            (_, clearings) <- afterCorrection
            findActiveClearingsOn debt1M clearings `shouldBe` []

    describe "無関係な充当への影響を明示する（消込は全体として取り消される）" $ do
        let
            reverseDebtA = ReverseWithClearings debtA (eid 90) (day 2027 4 30) why
        it "reports allocations to other entries that are cancelled together" $
            fmap collateralAllocations (correct bulk reverseDebtA)
                `shouldBe` Right [CollateralAllocation (cid 1) debtBL bulkL 200000]
        it "reports nothing when every allocation belongs to the entry" $
            fmap collateralAllocations (correct full (reverseJe1 why)) `shouldBe` Right []

    describe "J10-10 一連の訂正イベントは一つの判断の結果として返る" $
        it "all events of the correction come out of one decision, sharing the reason" $
            case correct full (reverseJe1 (reason "誤った仕訳")) of
                Right evs -> do
                    [r | ClearingCancelled _ r <- clearingEvents evs] `shouldBe` replicate 2 (reason "誤った仕訳")
                    [origin e | JournalDrafted e <- journalEvents evs] `shouldBe` [ReversalOf je1 (reason "誤った仕訳")]
                Left es -> expectationFailure (show es)
    where
        journalEventEntry = \case
            JournalDrafted e -> entryId e
            JournalDraftEdited e -> entryId e
            JournalDraftDiscarded i -> i
            JournalPosted i -> i
