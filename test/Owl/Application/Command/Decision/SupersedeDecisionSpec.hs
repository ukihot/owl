-- | 確定済みの会計判断の置換え（FR-DEC-006）。
module Owl.Application.Command.Decision.SupersedeDecisionSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Test.Hspec

import Owl.Application.Command.Decision.SupersedeDecision
import Owl.Application.Command.Env
import Owl.Application.Command.Error (AppError (..))
import Owl.Application.Command.Transaction.RecordTransaction (recordTransaction)
import Owl.Application.Port.Decision.SupersedeDecision
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Application.Port.Resolve.Input
    ( ChangeRequest (..)
    , DecisionRequest (..)
    , JournalRequest (..)
    , LineRequest (..)
    , OutcomeRequest (..)
    )
import Owl.Application.Port.Resolve.Reference
import Owl.Application.Port.Transaction.RecordTransaction (RecordTransactionResponse (..))
import Owl.Domain.Book
import Owl.Domain.Book.Account (Side (..))
import Owl.Domain.Policy (Treatment (..))
import Owl.Domain.Shared.Change (ChangeCategory (..))
import Support.AppFixtures

import Owl.Domain.Decision qualified as Decision


expensed :: Text -> DecisionRequest
expensed fact =
    (capitalize fact)
        { drTreatment = Expense
        , drOutcome =
            PostLines
                ( LineRequest "5110" Debit 100000 Nothing Nothing Nothing Nothing Nothing
                    :| [LineRequest "2012" Credit 100000 (Just "機材商事") Nothing Nothing Nothing Nothing]
                )
        , drReason = Just "少額のため費用処理"
        , drChange = Just ChangeNone
        , drPeriodEffects = []
        , drImpracticable = Nothing
        }


spec :: Spec
spec = describe "supersedeDecision" $ do
    it "FR-DEC-006 confirms a new decision and keeps the old one as superseded by it" $ do
        s <- bookCreated
        p <- expectCommitted (recordTransaction (envOn 2) s purchase)
        let
            earlier = committedState p
            response = committedResponse p
        old <- expectResolved (resolveDecision (bookDecisions earlier) (responseDecision response))
        c <-
            expectCommitted
                ( supersedeDecision
                    (envOn 3)
                    earlier
                    ( SupersedeDecisionRequest
                        (responseDecision response)
                        (expensed (responseFact response))
                        "判断の誤り"
                        (Just (JournalRequest "機材の購入（費用処理）" False))
                    )
                )
        let
            later = committedState c
        new <-
            expectResolved
                (resolveDecision (bookDecisions later) (responseSupersedingDecision (committedResponse c)))
        (Decision.decisionStatus <$> Decision.findDecision new (bookDecisions later))
            `shouldBe` Just Decision.Confirmed
        (Decision.decisionStatus <$> Decision.findDecision old (bookDecisions later))
            `shouldSatisfy` \case Just (Decision.Superseded by _) -> by == new; _ -> False
        responseSupersedingEntry (committedResponse c) `shouldSatisfy` (/= Nothing)
    it "rejects superseding a proposal through the domain" $ do
        (s, fact, d) <- proposed
        supersedeDecision
            (envOn 4)
            s
            ( SupersedeDecisionRequest
                (displayDecisionIn (bookDecisions s) d)
                (expensed (displayFactIn (bookFacts s) fact))
                "誤り"
                Nothing
            )
            `shouldSatisfy` isRejected
    it "rejects an empty reason before reaching the domain" $ do
        (s, fact, d) <- proposed
        requestErrors
            ( supersedeDecision
                (envOn 4)
                s
                ( SupersedeDecisionRequest
                    (displayDecisionIn (bookDecisions s) d)
                    (expensed (displayFactIn (bookFacts s) fact))
                    ""
                    Nothing
                )
            )
            `shouldBe` [EmptyReason "reason"]
    it "C1 AC-068 rejects a supersession without a change category and records the chosen one" $ do
        s <- bookCreated
        p <- expectCommitted (recordTransaction (envOn 2) s purchase)
        let
            earlier = committedState p
            response = committedResponse p
            supersede change =
                supersedeDecision
                    (envOn 3)
                    earlier
                    ( SupersedeDecisionRequest
                        (responseDecision response)
                        (expensed (responseFact response)) {drChange = change}
                        "判断の誤り"
                        (Just (JournalRequest "機材の購入（費用処理）" False))
                    )
        supersede Nothing `shouldBe` Left (Rejected [BookDecisionError Decision.ChangeCategoryRequired])
        supersede (Just ChangeEstimate)
            `shouldBe` Left (Rejected [BookDecisionError (Decision.EstimateChangeOnKind Decision.Recognition)])
        c' <- expectCommitted (supersede (Just ChangePresentation))
        new <-
            expectResolved
                ( resolveDecision
                    (bookDecisions (committedState c'))
                    (responseSupersedingDecision (committedResponse c'))
                )
        (Decision.decisionChange <$> Decision.findDecision new (bookDecisions (committedState c')))
            `shouldBe` Just (Just PresentationChange)
