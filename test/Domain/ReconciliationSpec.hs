module Domain.ReconciliationSpec (spec) where

import Control.Monad (foldM)
import Data.Time.Calendar (Day)
import Test.Hspec hiding (context)
import Test.QuickCheck (checkCoverage, cover, elements, forAll)

import Data.Set qualified as Set

import Domain.Book.Account (Side (..))
import Domain.Ingestion (ImportId, ObservationId)
import Domain.Reconciliation
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.DateRange (DateRange, mkDateRange)
import Domain.Shared.Id (LineId (..))
import Support.Fixtures
import Support.LedgerFixtures
    ( ctxOpen
    , decisionId
    , draft
    , eid
    , fromDecision
    , givenWith
    , line
    , posted
    )

import Domain.Ledger.Journal qualified as J


recA, recB :: ReconciliationId
recA = mkId 801
recB = mkId 802


source :: ImportId
source = mkId 810


obsA, obsB :: ObservationId
obsA = mkId 820
obsB = mkId 821


first, lastDay, transaction :: Day
first = day 2027 2 1
lastDay = day 2027 2 28
transaction = day 2027 2 10


bankLine :: LineId
bankLine = LineId (eid 81) 1


tracePair :: Pair -> (ObservationId, LineId, PairBasis)
tracePair pair = (pairObservation pair, pairLine pair, pairBasis pair)


ledger :: J.LedgerState
ledger =
    givenWith
        ctxOpen
        ( posted
            (eid 81)
            (fromDecision 81 "dec:81:1" (draft transaction "入金" [line bank Debit 1000, line sales Credit 1000]))
        )


withContext :: (DateRange -> ReconciliationContext -> Expectation) -> Expectation
withContext verify = case (mkDateRange first lastDay, mkDateRange transaction lastDay) of
    (Just period, Just covered) -> verify period (ReconciliationContext account sourceData ledger trace (== mkId 850))
        where
            account i
                | i == bank = Just Debit
                | otherwise = Nothing
            sourceData i
                | i == source =
                    Just
                        ( StatementSource
                            bank
                            (Just covered)
                            [ StatementObservation obsA transaction (yen 1000) Nothing (Just (mkId 830))
                            , StatementObservation obsB lastDay (yen 100) (Just (yen 1100)) Nothing
                            ]
                        )
                | otherwise = Nothing
            trace i
                | i == mkId 830 = Set.singleton (decisionId 81)
                | otherwise = Set.empty
    _ -> expectationFailure "invalid fixture date range"


run
    :: ReconciliationContext
    -> [ReconciliationCommand]
    -> (ReconciliationState -> Expectation)
    -> Expectation
run context commands verify = case foldM step emptyReconciliations commands of
    Left errors -> expectationFailure ("fixture rejected: " <> show errors)
    Right state -> verify state
    where
        step state command = foldl' applyEvent state <$> decide context command state


start :: DateRange -> ReconciliationId -> ReconciliationCommand
start coverage i = StartReconciliation i bank [source] coverage Nothing Nothing


spec :: Spec
spec = do
    describe "FR-REC-001 FR-REC-002 R1" $ do
        it "suggests the unique matching line via a confirmed decision and keeps the trace basis" $
            withContext $ \coverage context ->
                run context [start coverage recA] $ \state -> do
                    proposeTracePairs context recA state
                        `shouldBe` [TraceCandidate obsA bankLine (mkId 830) (decisionId 81)]
                    run context [start coverage recA, PairItems recA obsA bankLine UseTrace] $ \paired ->
                        fmap (map tracePair . reconciliationPairs) (findReconciliation recA paired)
                            `shouldBe` Just [(obsA, bankLine, ViaTrace (mkId 830) (decisionId 81))]
        it "rejects already paired observations and lines across reconciliations" $
            withContext $ \coverage context ->
                run
                    context
                    [start coverage recA, start coverage recB, PairItems recA obsA bankLine (ManualPair why)]
                    $ \state -> do
                        decide context (PairItems recB obsA bankLine (ManualPair why)) state
                            `shouldBe` Left [ObservationAlreadyPaired obsA, LineAlreadyPaired bankLine]
                        decide context (PairItems recB (mkId 999) (LineId (eid 99) 1) UseTrace) state
                            `shouldBe` Left [ObservationOutsideReconciliation (mkId 999), LineOutsideReconciliation (LineId (eid 99) 1)]
        it "exercises valid and invalid line references" $
            checkCoverage $
                forAll (elements [(True, bankLine), (False, LineId (eid 81) 2)]) $ \(valid, candidate) ->
                    cover 40 valid "bank line" $
                        cover 40 (not valid) "another account" $
                            withContext $ \coverage context ->
                                run context [start coverage recA] $ \state ->
                                    case decide context (PairItems recA obsA candidate (ManualPair why)) state of
                                        Right [ItemsPaired _ _] -> valid `shouldBe` True
                                        Left [LineOutsideReconciliation _] -> valid `shouldBe` False
                                        result -> expectationFailure ("unexpected result: " <> show result)
        it "validates the account and every source" $
            withContext $ \coverage context ->
                decide
                    context
                    (StartReconciliation recA payable [source, mkId 999] coverage Nothing Nothing)
                    emptyReconciliations
                    `shouldBe` Left [AccountNotReconcilable payable, SourceAccountMismatch source, SourceNotFound (mkId 999)]
    describe "R2 R3 FR-REC-003 FR-REC-004 FR-REC-005 FR-REC-006 FR-REC-007 FR-REC-010" $ do
        it "retains open issues, the uncovered range and independent balances at confirmation" $
            withContext $ \coverage context ->
                run
                    context
                    [ start coverage recA
                    , PairItems recA obsA bankLine UseTrace
                    , ConfirmReconciliation recA (declaredUser "owner")
                    ]
                    $ \state -> do
                        fmap reconciliationStatus (findReconciliation recA state)
                            `shouldBe` Just
                                ( ReconciliationConfirmedStatus
                                    (declaredUser "owner")
                                    ( RecResult
                                        (yen 1000)
                                        (Just (yen 1100))
                                        (Just (yen 100))
                                        [obsB]
                                        []
                                        (Just (yen 100))
                                        (maybe [] pure (mkDateRange first (day 2027 2 9)))
                                    )
                                )
                        decide context (UnpairItems recA obsA why) state `shouldRejectWith` ReconciliationNotDraft recA
        it "separates a justified difference from the original discrepancy" $
            withContext $ \coverage context ->
                run
                    context
                    [ start coverage recA
                    , PairItems recA obsA bankLine UseTrace
                    , JustifyDifference recA (Left obsB) TimingDifference why
                    , ConfirmReconciliation recA (declaredUser "owner")
                    ]
                    $ \state -> do
                        fmap reconciliationStatus (findReconciliation recA state)
                            `shouldSatisfy` ( \case
                                                Just (ReconciliationConfirmedStatus _ result) -> difference result == Just (yen 100) && unexplained result == Just (yen 0)
                                                _ -> False
                                            )
                        fmap
                            ( map (\j -> (justificationTarget j, justificationKind j, justificationReason j))
                                . reconciliationJustifications
                            )
                            (findReconciliation recA state)
                            `shouldBe` Just [(Left obsB, TimingDifference, why)]
        it "does not equate missing statements with reconciliation" $
            withContext $ \coverage context ->
                run
                    context
                    [ StartReconciliation recA bank [] coverage Nothing Nothing
                    , ConfirmReconciliation recA (declaredUser "owner")
                    ]
                    $ \state ->
                        fmap reconciliationStatus (findReconciliation recA state)
                            `shouldBe` Just
                                ( ReconciliationConfirmedStatus
                                    (declaredUser "owner")
                                    (RecResult (yen 1000) Nothing Nothing [] [bankLine] Nothing [coverage])
                                )
        it "requires existing evidence for a manual balance and rejects out-of-period dates" $
            withContext $ \coverage context ->
                decide
                    context
                    ( StartReconciliation
                        recA
                        bank
                        [source]
                        coverage
                        (Just (ManualBalance (day 2027 3 1) (yen 1000) (mkId 999)))
                        Nothing
                    )
                    emptyReconciliations
                    `shouldBe` Left [StatementBalanceOutsideCoverage (day 2027 3 1), StatementEvidenceUnavailable (mkId 999)]
    describe "FR-REC-008 FR-REC-009 R4" $
        it "derives staleness on an added or reversed line and keeps the saved result" $
            withContext $ \coverage context ->
                run
                    context
                    [ start coverage recA
                    , PairItems recA obsA bankLine UseTrace
                    , ConfirmReconciliation recA (declaredUser "owner")
                    ]
                    $ \state -> do
                        staleReconciliations ledger state `shouldBe` []
                        let
                            addition = draft (day 2027 2 12) "追加" [line bank Debit 75, line sales Credit 75]
                        let
                            original =
                                fromDecision 81 "dec:81:1" (draft transaction "入金" [line bank Debit 1000, line sales Credit 1000])
                        let
                            added = givenWith ctxOpen (posted (eid 81) original <> posted (eid 82) addition)
                        let
                            reversed = givenWith ctxOpen (posted (eid 81) original <> [J.Reverse (eid 81) (eid 83) (day 2027 3 2) why])
                        staleReconciliations added state `shouldBe` [recA]
                        staleReconciliations reversed state `shouldBe` [recA]
                        fmap (map tracePair . reconciliationPairs) (findReconciliation recA state)
                            `shouldBe` Just [(obsA, bankLine, ViaTrace (mkId 830) (decisionId 81))]
