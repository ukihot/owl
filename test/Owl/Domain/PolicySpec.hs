module Owl.Domain.PolicySpec (spec) where

import Control.Monad (foldM)
import Data.Time.Calendar (Day)
import Test.Hspec
import Test.QuickCheck (checkCoverage, chooseInteger, cover, forAll)

import Data.Set qualified as Set

import Owl.Domain.Policy
import Owl.Domain.Shared.Id (PolicyRef (..), mkPolicyId)
import Owl.Domain.Shared.Money (RoundingMethod (..))
import Owl.Domain.Shared.Ref
import Support.Fixtures


jan, feb, mar :: Day
jan = day 2027 1 1
feb = day 2027 2 1
mar = day 2027 3 1


adopt :: Day -> PolicyContent -> PolicyCommand
adopt date contents = AdoptPolicyVersion defaultPolicyId contents date why


run :: [PolicyCommand] -> (PolicyState -> Expectation) -> Expectation
run commands verify = case foldM step emptyPolicyState commands of
    Left errors -> expectationFailure ("fixture commands rejected: " <> show errors)
    Right state -> verify state
    where
        step state command = foldl' applyEvent state <$> decide Nothing command state


spec :: Spec
spec = do
    describe "PO1 PO3 PO4 FR-POL-002 FR-POL-003 FR-POL-004 FR-POL-005" $ do
        it "retains previous versions and selects the applicable version at both boundaries"
            $ run
                [ adopt jan defaultPolicyContent
                , AdoptPolicyVersion
                    defaultPolicyId
                    defaultPolicyContent {policyRounding = HalfEven}
                    feb
                    (reason "端数処理の変更")
                ]
            $ \state -> do
                let
                    first = PolicyRef defaultPolicyId 1
                let
                    second = PolicyRef defaultPolicyId 2
                map
                    (\date -> versionRef <$> applicablePolicy date state)
                    [day 2026 12 31, jan, day 2027 1 31, feb, mar]
                    `shouldBe` [Nothing, Just first, Just first, Just second, Just second]
                fmap (policyRounding . versionContent) (findPolicyVersion first state) `shouldBe` Just Down
                versionReason <$> findPolicyVersion second state `shouldBe` Just (reason "端数処理の変更")
                displayRef (RefPolicy second) `shouldBe` "owl-jp-ifrs-oriented@2"
        it "rejects matching or earlier dates for all policy ids" $
            run [adopt feb defaultPolicyContent] $ \state -> do
                case mkPolicyId "another-policy" of
                    Nothing -> expectationFailure "valid policy ID"
                    Just other -> do
                        decide Nothing (AdoptPolicyVersion other defaultPolicyContent feb why) state
                            `shouldRejectWith` PolicyDateNotIncreasing feb
                        decide Nothing (AdoptPolicyVersion other defaultPolicyContent jan why) state
                            `shouldRejectWith` PolicyDateNotIncreasing feb
                        case decide Nothing (AdoptPolicyVersion other defaultPolicyContent mar why) state of
                            Right [PolicyVersionAdopted version] -> versionRef version `shouldBe` PolicyRef other 1
                            result -> expectationFailure ("expected newly adopted policy: " <> show result)
        it "rejects ambiguous or invalid policy slugs" $
            map mkPolicyId ["", " ", "../other", "other@1", "Other", "-other", "other-", "other--policy"]
                `shouldBe` replicate 8 Nothing
    describe "PO2 FR-BOOK-003 FR-POL-004" $ do
        it "rejects adoption through the closing date itself and accepts the next day" $ do
            decide (Just feb) (adopt feb defaultPolicyContent) emptyPolicyState
                `shouldRejectWith` PolicyDateInClosedPeriod feb
            case decide (Just feb) (adopt (day 2027 2 2) defaultPolicyContent) emptyPolicyState of
                Right [PolicyVersionAdopted version] -> versionEffectiveFrom version `shouldBe` day 2027 2 2
                result -> expectationFailure ("expected adoption: " <> show result)
        it "exercises accepted and rejected dates across the closing boundary" $
            checkCoverage $
                forAll (chooseInteger (1, 28)) $ \n ->
                    let
                        afterClose = n > 14
                        date = day 2027 2 (fromInteger n)
                    in
                        cover 40 afterClose "open day" $
                            cover 40 (not afterClose) "closed day" $
                                case decide (Just (day 2027 2 14)) (adopt date defaultPolicyContent) emptyPolicyState of
                                    Right [PolicyVersionAdopted _] -> afterClose
                                    Left [PolicyDateInClosedPeriod _] -> not afterClose
                                    _ -> False
    describe "PO5 FR-POL-001 FR-POL-006 付録B" $ do
        it "installs the documented framework, thresholds and treatment support" $ do
            policyFramework `shouldBe` FullIFRS
            complianceClaim `shouldBe` NotClaimed
            capitalizationThreshold defaultPolicyContent `shouldBe` yen 100000
            evidenceRule defaultPolicyContent `shouldBe` EvidenceRule True True True
            depreciationDefaults defaultPolicyContent
                `shouldBe` DepreciationDefaults StraightLine FromAvailableMonth (yen 0)
            supportedTreatments defaultPolicyContent
                `shouldBe` Set.fromList
                    [ Expense
                    , CapitalizePPE
                    , RecognizePayable
                    , RecognizeReceivable
                    , RecognizeRevenue
                    , SettleOpenItem
                    , TransferFunds
                    , OwnerEquity
                    , Borrow
                    , Repay
                    , NoEntry
                    , Depreciate
                    , Dispose
                    ]
        it "rejects simultaneous invalid dates and monetary defaults with specific causes" $
            decide
                (Just jan)
                ( adopt
                    jan
                    defaultPolicyContent
                        { capitalizationThreshold = yen (-1)
                        , depreciationDefaults = DepreciationDefaults StraightLine FromAvailableMonth (yen (-2))
                        }
                )
                emptyPolicyState
                `shouldBe` Left [PolicyDateInClosedPeriod jan, NegativeCapitalizationThreshold, NegativeDefaultResidual]
