module Owl.Query.HistorySpec (spec) where

import Data.Foldable (toList)
import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Owl.Application.Command.Book.CreateBook
import Owl.Application.Command.Env
import Owl.Application.Command.Fact.RecordFact
import Owl.Application.Port.Fact.RecordFact
import Owl.Domain.Book hiding (createBook)
import Owl.Query.History
import Support.AppFixtures

import Owl.Domain.Fact qualified as F


spec :: Spec
spec = do
    it "FR-HIS-014 AC-071 includes the known time of error assessments, defaulted when omitted" $ do
        (s, i) <- proposedAssessment
        knowledgeAt (fromGregorian 2027 3 1) s
            `shouldSatisfy` elem (KnownErrorAssessment i (F.DefaultedToRecordedDay (fromGregorian 2027 3 1)))
        knowledgeAt (fromGregorian 2027 2 28) s
            `shouldSatisfy` notElem (KnownErrorAssessment i (F.DefaultedToRecordedDay (fromGregorian 2027 3 1)))
    it "FR-HIS-014 distinguishes a late entry from knowledge declared at the prior date" $ do
        genesis <- expectCommitted (createBook (envOn 1) emptyBookState createRequest)
        let
            date = fromGregorian 2027 2 28
        late <-
            expectCommitted
                ( recordFact
                    (envOn 2)
                    (committedState genesis)
                    (RecordFactRequest (Just date) purchaseContent F.AsConfirmed "請求書")
                )
        let
            tx c = (committedTx c, toList (committedEvents c))
            history = [tx late, tx genesis]
            recordedBefore = asRecordedAt (AtTransaction (txId (committedTx genesis))) history
        fmap (F.allFacts . bookFacts) recordedBefore `shouldBe` Right []
        asRecordedAt (AtTransaction (txId (committedTx late))) history
            `shouldBe` Right (committedState late)
        case knowledgeAt date (committedState late) of
            [KnownRevision _ rev] -> F.revisionKnownOn rev `shouldBe` F.Declared date
            other -> expectationFailure (show other)
        knowledgeAt (fromGregorian 2027 2 27) (committedState late) `shouldBe` []
