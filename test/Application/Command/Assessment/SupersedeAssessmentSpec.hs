-- | 確定済みの評価判断の改訂（FR-CHG-002）。
module Application.Command.Assessment.SupersedeAssessmentSpec (spec) where

import Test.Hspec

import Application.Command.Assessment.SupersedeAssessment
import Application.Command.Env
import Application.Command.Error (AppError (..))
import Application.Port.Assessment.SupersedeAssessment
import Application.Port.Resolve.Reference
import Domain.Assessment
import Domain.Book (BookError (..), bookAssessments, bookLedger)
import Domain.Ledger.Journal (entryId, findPostedEntries)
import Support.AppFixtures
import Support.Fixtures (reason)


spec :: Spec
spec = describe "supersedeAssessment" $ do
    it "confirms the new assessment and keeps the old one as superseded with the reason" $ do
        (s, old) <- confirmedAssessment
        subject <-
            firstOf [displayEntryIn (bookLedger s) (entryId e) | e <- findPostedEntries (bookLedger s)]
        c <-
            expectCommitted
                ( supersedeAssessment
                    (envOn 6)
                    s
                    ( SupersedeAssessmentRequest
                        (displayAssessmentIn (bookAssessments s) old)
                        (errorAssessment subject)
                        "回答の見直し"
                    )
                )
        let
            later = bookAssessments (committedState c)
        new <-
            expectResolved (resolveAssessment later (responseSupersedingAssessment (committedResponse c)))
        (assessmentStatus <$> findAssessment new later) `shouldBe` Just Confirmed
        (assessmentStatus <$> findAssessment old later) `shouldBe` Just (Superseded new (reason "回答の見直し"))
    it "rejects superseding a proposal" $ do
        (s, i) <- proposedAssessment
        subject <-
            firstOf [displayEntryIn (bookLedger s) (entryId e) | e <- findPostedEntries (bookLedger s)]
        supersedeAssessment
            (envOn 6)
            s
            ( SupersedeAssessmentRequest
                (displayAssessmentIn (bookAssessments s) i)
                (errorAssessment subject)
                "見直し"
            )
            `shouldBe` Left (Rejected [BookAssessmentError (WrongAssessmentStatus i)])
