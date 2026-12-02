-- | 消込の記録（UC-004, FR-CLR-001）。
module Owl.Application.Command.Clearing.RecordClearingSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Clearing.RecordClearing
import Owl.Application.Command.Env
import Owl.Application.Port.Clearing.RecordClearing
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Application.Port.Resolve.Reference (resolveClearing)
import Owl.Domain.Book
import Owl.Domain.Clearing (ClearingStatus (..), clearingStatus, findClearing)
import Support.AppFixtures


spec :: Spec
spec = describe "recordClearing" $ do
    it "records a clearing between the payable and the payment lines" $ do
        (_, c) <- cleared
        i <-
            expectResolved
                (resolveClearing (bookClearing (committedState c)) (responseClearing (committedResponse c)))
        clearingStatus <$> findClearing i (bookClearing (committedState c)) `shouldBe` Just Active
    it "rejects over-clearing through the domain (C2, AC-014)" $ do
        sc <- scenario
        recordClearing
            (envOn 4)
            (scState sc)
            (clearingRequest sc)
                { crAllocations = [AllocationRequest (scPurchase sc <> "/2") (scPayment sc <> "/1") 60001]
                }
            `shouldSatisfy` isRejected
    it "rejects a line number that is not a number" $ do
        sc <- scenario
        requestErrors
            ( recordClearing
                (envOn 4)
                (scState sc)
                (clearingRequest sc)
                    { crAllocations = [AllocationRequest (scPurchase sc <> "/x") (scPayment sc <> "/1") 1]
                    }
            )
            `shouldBe` [MalformedReference (scPurchase sc <> "/x")]
    it "rejects a line reference without a line number" $ do
        sc <- scenario
        requestErrors
            ( recordClearing
                (envOn 4)
                (scState sc)
                (clearingRequest sc) {crAllocations = [AllocationRequest (scPurchase sc) (scPayment sc <> "/1") 1]}
            )
            `shouldBe` [MalformedReference (scPurchase sc)]
    it "reports every request problem at once" $ do
        sc <- scenario
        requestErrors
            ( recordClearing
                (envOn 4)
                (scState sc)
                (clearingRequest sc)
                    { crAccount = "9999"
                    , crAllocations = [AllocationRequest "JE-00000000/1" (scPayment sc <> "/1") 0]
                    }
            )
            `shouldBe` [UnknownAccountCode "9999", UnknownReference "JE-00000000/1", NonPositiveAmount 0]
