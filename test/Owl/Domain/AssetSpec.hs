module Owl.Domain.AssetSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Time.Calendar (Day)
import Test.Hspec hiding (after, before, context)
import Test.QuickCheck (checkCoverage, chooseInteger, cover, forAll)

import Data.Map.Strict qualified as Map

import Owl.Domain.Asset
import Owl.Domain.Book.Account (Side (..))
import Owl.Domain.Counterparty (emptyCounterparties)
import Owl.Domain.Period.FiscalYear (PeriodId (..))
import Owl.Domain.Shared.Actor (Actor (User))
import Owl.Domain.Shared.Money (RoundingMethod (..), minor, toMoney)
import Owl.Domain.Shared.Ref (EntityRef (..))
import Support.Fixtures
import Support.LedgerFixtures (ctxOpen, decisionId, eid, fy2027, line)

import Owl.Domain.Decision qualified as D
import Owl.Domain.Fact qualified as F
import Owl.Domain.Ledger.Journal qualified as J
import Owl.Domain.Policy qualified as P


resource :: ResourceId
resource = mkId 901


acquired, available :: Day
acquired = day 2027 1 10
available = day 2027 2 5


input :: Maybe Day -> ResourceInput
input use = ResourceInput "加工機" acquired use (Just "serial-1") []


accounts :: AssetAccounts
accounts = AssetAccounts equipment accumDep supplies


recognition :: D.DecisionInput
recognition =
    D.DecisionInput
        (RefResource resource :| [])
        D.Recognition
        P.CapitalizePPE
        ( D.Postings
            ((line equipment Debit 1000000) {J.liResource = Just resource} :| [line payable Credit 1000000])
            Nothing
        )
        (Just why)
        []
        []
        Nothing
        (User "owner")
        acquired
        acquired
        False
        Nothing
        []
        Nothing


withContext :: (AssetContext -> Expectation) -> Expectation
withContext verify =
    case P.decide
        Nothing
        (P.AdoptPolicyVersion P.defaultPolicyId P.defaultPolicyContent (day 2027 1 1) why)
        P.emptyPolicyState of
        Left errors -> expectationFailure ("policy rejected: " <> show errors)
        Right events -> do
            let
                policies = foldl' P.applyEvent P.emptyPolicyState events
            let
                context =
                    D.DecisionContext
                        F.emptyFactState
                        policies
                        (== RefResource resource)
                        ctxOpen
                        J.emptyLedger
                        (const False)
                        fy2027
            case D.decide
                context
                ( D.RecordDecision
                    (decisionId 91)
                    recognition
                    (Just (D.JournalTarget (eid 91) J.Regular "取得" True Nothing []))
                )
                D.emptyDecisionState of
                Left errors -> expectationFailure ("recognition rejected: " <> show errors)
                Right effects ->
                    verify
                        (foldl' advance (AssetContext context D.emptyDecisionState) (map AssetDecisionEffect effects))


advance :: AssetContext -> AssetEffect -> AssetContext
advance context = \case
    AssetDecisionEffect (D.DecisionChanged event) -> context {assetDecisions = D.applyEvent (assetDecisions context) event}
    AssetDecisionEffect (D.DecisionJournal event) ->
        let
            decisions = assetDecisionContext context
        in
            context
                { assetDecisionContext =
                    decisions {D.decisionLedger = J.applyEvent (D.decisionLedger decisions) event}
                }
    AssetChanged _ -> context


withAsset :: Maybe Day -> (AssetContext -> AssetState -> Expectation) -> Expectation
withAsset whenAvailable verify = withContext $ \context ->
    step context emptyAssets (RegisterResource resource (input whenAvailable)) $ \registered state ->
        step
            registered
            state
            ( EstablishValuation
                resource
                (decisionId 91)
                (decisionId 92)
                accounts
                (yen 1000000)
                (EstimateInput 60 (yen 0))
                why
            )
            verify


step
    :: AssetContext
    -> AssetState
    -> AssetCommand
    -> (AssetContext -> AssetState -> Expectation)
    -> Expectation
step context state command verify =
    case decide context command state of
        Left errors -> expectationFailure ("asset command rejected: " <> show errors)
        Right effects ->
            verify
                (foldl' advance context effects)
                (foldl' applyEvent state [event | AssetChanged event <- effects])


spec :: Spec
spec = do
    describe "AS2 AS4 FR-AST-006 FR-AST-008 AC-059" $ do
        it
            "starts at the first day of the available month, records rounding and exhausts the depreciable base"
            $ case calculateStraightLine Down available (yen 1000000) (yen 0) 60 of
                Left errors -> expectationFailure (show errors)
                Right charges -> do
                    length charges `shouldBe` 60
                    take 1 (map (\c -> (chargeMonth c, chargeAmount c)) charges) `shouldBe` [(day 2027 2 1, yen 16666)]
                    sum (map (minor . chargeAmount) charges) `shouldBe` 1000000
                    map (D.calculationResult . chargeCalculation) charges `shouldBe` map chargeAmount charges
        it "validates zero life, negative base and residual above the base" $ do
            calculateStraightLine Down available (yen 100) (yen 0) 0 `shouldRejectWith` InvalidUsefulLife
            calculateStraightLine Down available (yen (-1)) (yen 0) 12 `shouldRejectWith` NegativeAssetBase
            calculateStraightLine Down available (yen 10) (yen 11) 12 `shouldRejectWith` InvalidResidual
        it "covers valid and invalid residuals and handles huge balances exactly" $
            checkCoverage $
                forAll (chooseInteger (0, 20)) $ \n ->
                    let
                        base = 2 ^ (70 :: Int)
                        valid = n <= 10
                        residual = base + n - 10
                    in
                        cover 40 valid "residual within cost" $
                            cover 40 (not valid) "residual exceeds cost" $
                                case calculateStraightLine HalfEven available (yen base) (yen residual) 5 of
                                    Right charges -> valid && length charges == 5 && sum (map (minor . chargeAmount) charges) == base - residual
                                    Left [InvalidResidual] -> not valid
                                    _ -> False
    describe "AS1 AS3 FR-AST-005 FR-AST-009 FR-AST-013 AC-060 AC-061" $ do
        it "rejects a missing recognition or inconsistent cost" $
            withContext $ \context ->
                step context emptyAssets (RegisterResource resource (input (Just available))) $ \registered state -> do
                    decide
                        registered
                        ( EstablishValuation
                            resource
                            (decisionId 99)
                            (decisionId 92)
                            accounts
                            (yen 1000000)
                            (EstimateInput 60 (yen 0))
                            why
                        )
                        state
                        `shouldRejectWith` InvalidRecognition (decisionId 99)
                    decide
                        registered
                        ( EstablishValuation
                            resource
                            (decisionId 91)
                            (decisionId 92)
                            accounts
                            (yen 999999)
                            (EstimateInput 60 (yen 0))
                            why
                        )
                        state
                        `shouldRejectWith` RecognitionCostMismatch
        it "does not depreciate before use and drafts exactly one tagged entry with its computation" $
            withAsset (Just available) $ \context state -> do
                let
                    ids = Map.singleton resource (decisionId 93, eid 93)
                decide context (RunDepreciation (PeriodId "2027-01") (day 2027 1 31) ids False) state
                    `shouldBe` Right []
                step context state (RunDepreciation (PeriodId "2027-02") (day 2027 2 28) ids False) $ \after saved -> do
                    let
                        entry = J.findEntry (eid 93) (D.decisionLedger (assetDecisionContext after))
                    J.entryStatus <$> entry `shouldBe` Just J.Draft
                    fmap (map J.lineResource . J.journalLines) entry `shouldBe` Just [Just resource, Just resource]
                    fmap (D.inputCalculation . D.decisionInput) (D.findDecision (decisionId 93) (assetDecisions after))
                        `shouldSatisfy` (\case Just (Just calculation) -> D.calculationResult calculation == yen 16666; _ -> False)
                    decide after (RunDepreciation (PeriodId "2027-02") (day 2027 2 28) Map.empty False) saved
                        `shouldBe` Right []
        it "does not generate an entry when the available date is absent" $
            withAsset Nothing $ \context state ->
                decide context (RunDepreciation (PeriodId "2027-02") (day 2027 2 28) Map.empty False) state
                    `shouldBe` Right []
    describe "AS5 AS6 FR-AST-011 FR-AST-012" $ do
        it "retains the original estimate and uses posted carrying value for a prospective change" $
            withAsset (Just available) $ \context state -> do
                let
                    ids = Map.singleton resource (decisionId 93, eid 93)
                step context state (RunDepreciation (PeriodId "2027-02") (day 2027 2 28) ids True) $ \posted before ->
                    step
                        posted
                        before
                        ( ReviseEstimate
                            resource
                            (decisionId 94)
                            (day 2027 3 1)
                            (EstimateInput 10 (yen 0))
                            (reason "耐用年数の見直し")
                        )
                        $ \after updated -> do
                            let
                                saved = findValuation resource updated
                            fmap (map estimateBase . valuationEstimates) saved `shouldBe` Just [yen 983334, yen 1000000]
                            J.entryStatus <$> J.findEntry (eid 93) (D.decisionLedger (assetDecisionContext after))
                                `shouldBe` Just J.Posted
        it "requires posted depreciation through the month of disposal" $
            withAsset (Just available) $ \context state ->
                decide
                    context
                    ( DisposeAsset
                        resource
                        (mkId 96)
                        (decisionId 96)
                        (eid 96)
                        (day 2027 2 28)
                        (yen 0)
                        (DisposalAccounts bank sales supplies)
                        why
                        False
                    )
                    state
                    `shouldRejectWith` DepreciationNotPosted resource (PeriodId "2027-02")
        it "posts a sale with the original cost, accumulated depreciation and gain and stops future charges" $
            withAsset (Just available) $ \context state -> do
                let
                    date = day 2027 2 28
                let
                    disposalFact = mkId 96
                let
                    facts = D.decisionFacts (assetDecisionContext context)
                let
                    content =
                        F.FactContent
                            F.ResourceDisposal
                            (F.FactDates date Nothing Nothing Nothing Nothing)
                            "売却"
                            Nothing
                            (yen 1100000)
                            []
                            Nothing
                case F.decide
                    (F.FactContext (const False) emptyCounterparties)
                    ( F.RecordFact
                        (F.KnowledgeInput (day 2027 4 12) Nothing)
                        disposalFact
                        F.AsConfirmed
                        (F.Manual why)
                        content
                    )
                    facts of
                    Left errors -> expectationFailure (show errors)
                    Right events -> do
                        let
                            loaded =
                                context
                                    { assetDecisionContext =
                                        (assetDecisionContext context) {D.decisionFacts = foldl' F.applyEvent facts events}
                                    }
                        step
                            loaded
                            state
                            (RunDepreciation (PeriodId "2027-02") date (Map.singleton resource (decisionId 93, eid 93)) True)
                            $ \posted prior ->
                                step
                                    posted
                                    prior
                                    ( DisposeAsset
                                        resource
                                        disposalFact
                                        (decisionId 96)
                                        (eid 96)
                                        date
                                        (yen 1100000)
                                        (DisposalAccounts bank sales supplies)
                                        why
                                        True
                                    )
                                    $ \sold updated -> do
                                        let
                                            ledger = D.decisionLedger (assetDecisionContext sold)
                                        fmap
                                            (map (\l -> (J.lineAccount l, J.lineSide l, minor (toMoney (J.lineAmount l)))) . J.journalLines)
                                            (J.findEntry (eid 96) ledger)
                                            `shouldBe` Just
                                                [ (equipment, Credit, 1000000)
                                                , (accumDep, Debit, 16666)
                                                , (bank, Debit, 1100000)
                                                , (sales, Credit, 116666)
                                                ]
                                        fmap (\valuation -> carryingAmount valuation ledger date) (findValuation resource updated)
                                            `shouldBe` Just (yen 0)
                                        decide sold (RunDepreciation (PeriodId "2027-03") (day 2027 3 31) Map.empty False) updated
                                            `shouldBe` Right []
