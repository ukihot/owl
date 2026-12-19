{- | 判断規則と自動提案（設計書 6.7.5、FR-DEC-013）。
提案は確定せず、複数一致では提案を作らない。並び順によらず同じ結果になる（P-16）。
-}
module Domain.Policy.DecisionRuleSpec (spec) where

import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Data.Set qualified as Set

import Domain.Fact (FactContent (..), FactDates (..), FactKind (..))
import Domain.Policy
import Domain.Shared.Money (Currency (..), Money (..))
import Support.Fixtures (mkId, reason)


fact :: FactContent
fact =
    FactContent {
        kind = Purchase
        , dates = FactDates (fromGregorian 2026 5 1) Nothing Nothing Nothing Nothing
        , description = "部品の購入"
        , counterparty = Just (mkId 5)
        , amount = Money JPY 110000
        , items = []
        , contract = Nothing
        }


rule :: DecisionRule
rule =
    DecisionRule {
        drId = "parts-purchase"
        , drVersion = 1
        , drWhen =
            RuleCondition {
                rcFactKind = Just Purchase
                , rcCounterparty = Just (mkId 5)
                , rcDescriptionContains = Just "部品"
                , rcMinAmount = Just (Money JPY 1000)
                , rcMaxAmount = Just (Money JPY 200000)
                , rcSourceAccount = Nothing
                }
        , drPropose =
            RuleOutcome {
                roTreatment = Expense
                , roLines =
                    [ RuleLineTemplate (mkId 11) Nothing Debit (3 / 5)
                    , RuleLineTemplate (mkId 12) Nothing Debit (2 / 5)
                    , RuleLineTemplate (mkId 13) Nothing Credit 1
                    ]
                }
        , drAutoConfirm = False
        }


policyWith :: [DecisionRule] -> PolicyVersion
policyWith rules =
    case decide
        Nothing
        ( AdoptPolicyVersion
            defaultPolicyId
            defaultPolicyContent {policyRules = Just rules}
            (fromGregorian 2026 1 1)
            (reason "判断規則の採用")
        )
        emptyPolicyState of
        Right [PolicyVersionAdopted version] -> version
        other -> error (show other)


spec :: Spec
spec = describe "FR-DEC-013 判断規則と自動提案" $ do
    it "proposes lines whose amounts come from the fact amount and balance" $ do
        case applyRules (policyWith [rule]) (RuleInput fact Nothing) of
            SingleProposal proposal -> do
                pdRuleId proposal `shouldBe` "parts-purchase"
                pdTreatment proposal `shouldBe` Expense
                map (\(_, _, _, m) -> m) (pdLines proposal)
                    `shouldBe` [Money JPY 66000, Money JPY 44000, Money JPY 110000]
                pdAutoConfirm proposal `shouldBe` False
            other -> expectationFailure (show other)
    it "does not propose when a condition does not match" $ do
        applyRules (policyWith [rule]) (RuleInput fact {description = "文具"} Nothing)
            `shouldBe` NoRuleMatched
        applyRules (policyWith [rule]) (RuleInput fact {amount = Money JPY 999} Nothing)
            `shouldBe` NoRuleMatched
        applyRules (policyWith [rule]) (RuleInput fact {counterparty = Nothing} Nothing)
            `shouldBe` NoRuleMatched
    it "makes no proposal when several rules match, regardless of order" $ do
        let
            other = rule {drId = "another", drVersion = 2}
        applyRules (policyWith [rule, other]) (RuleInput fact Nothing)
            `shouldBe` MultipleRulesMatched ["another", "parts-purchase"]
        applyRules (policyWith [other, rule]) (RuleInput fact Nothing)
            `shouldBe` MultipleRulesMatched ["another", "parts-purchase"]
    it "keeps the remainder on the last line of each side" $ do
        let
            thirds =
                rule {
                    drPropose =
                        RuleOutcome
                            Expense
                            [ RuleLineTemplate (mkId 11) Nothing Debit (1 / 3)
                            , RuleLineTemplate (mkId 12) Nothing Debit (1 / 3)
                            , RuleLineTemplate (mkId 13) Nothing Debit (1 / 3)
                            , RuleLineTemplate (mkId 14) Nothing Credit 1
                            ]
                    }
        case applyRules (policyWith [thirds]) (RuleInput fact {amount = Money JPY 100000} Nothing) of
            SingleProposal proposal ->
                map (\(_, _, _, m) -> m) (pdLines proposal)
                    `shouldBe` [Money JPY 33333, Money JPY 33333, Money JPY 33334, Money JPY 100000]
            other -> expectationFailure (show other)
    it "rejects invalid rules when the policy version is adopted" $ do
        let
            adopt rules =
                decide
                    Nothing
                    ( AdoptPolicyVersion
                        defaultPolicyId
                        defaultPolicyContent {policyRules = Just rules}
                        (fromGregorian 2026 1 1)
                        (reason "判断規則の採用")
                    )
                    emptyPolicyState
        adopt [rule, rule] `shouldSatisfy` isLeft
        adopt [rule {drId = " "}] `shouldSatisfy` isLeft
        adopt [rule {drVersion = 0}] `shouldSatisfy` isLeft
        adopt [rule {drPropose = RuleOutcome Expense []}] `shouldSatisfy` isLeft
        adopt
            [ rule {
                drPropose =
                    RuleOutcome Expense [RuleLineTemplate (mkId 11) Nothing Debit (1 / 2)]
                }
            ]
            `shouldSatisfy` isLeft
        adopt
            [ rule {
                drWhen =
                    (drWhen rule) {
                        rcMinAmount = Just (Money JPY 200000)
                        , rcMaxAmount = Just (Money JPY 1000)
                        }
                }
            ]
            `shouldSatisfy` isLeft
    it "rejects a rule whose treatment the policy does not support" $ do
        let
            contents =
                defaultPolicyContent {
                    policyRules = Just [rule]
                    , supportedTreatments = Set.fromList [NoEntry]
                    }
        decide
            Nothing
            ( AdoptPolicyVersion
                defaultPolicyId
                contents
                (fromGregorian 2026 1 1)
                (reason "判断規則の採用")
            )
            emptyPolicyState
            `shouldSatisfy` isLeft
    where
        isLeft = either (const True) (const False)
