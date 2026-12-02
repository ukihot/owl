-- | 消込の訂正（FR-CLR-010）。
module Owl.Application.Command.Clearing.CorrectClearingSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Clearing.CorrectClearing
import Owl.Application.Command.Env
import Owl.Application.Port.Clearing.CorrectClearing
import Owl.Application.Port.Clearing.RecordClearing (RecordClearingResponse (..))
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Application.Port.Resolve.Input (AllocationRequest (..), ClearingRequest (..))
import Owl.Application.Port.Resolve.Reference
import Owl.Domain.Book
import Owl.Domain.Shared.Money (Currency (..), Money (..), toMoney)
import Support.AppFixtures

import Owl.Domain.Clearing qualified as Clearing


corrected :: Scenario -> Integer -> ClearingRequest
corrected sc n =
    (clearingRequest sc)
        { crAllocations = [AllocationRequest (scPurchase sc <> "/2") (scPayment sc <> "/1") n]
        }


spec :: Spec
spec = describe "correctClearing" $ do
    it "FR-CLR-010 cancels the old clearing and records the corrected one that replaces it" $ do
        (sc, c) <- cleared
        let
            st = committedState c
            ref = responseClearing (committedResponse c)
        old <- expectResolved (resolveClearing (bookClearing st) ref)
        done <-
            expectCommitted
                (correctClearing (envOn 5) st (CorrectClearingRequest ref (corrected sc 50000) "金額の誤り"))
        let
            clearings = bookClearing (committedState done)
        new <-
            expectResolved (resolveClearing clearings (responseCorrectingClearing (committedResponse done)))
        (Clearing.clearingStatus <$> Clearing.findClearing old clearings) `shouldSatisfy` \case Just (Clearing.Cancelled _) -> True; _ -> False
        (Clearing.replaces =<< Clearing.findClearing new clearings) `shouldBe` Just old
        ( map (toMoney . Clearing.allocatedAmount) . Clearing.allocationList
                <$> Clearing.findClearing new clearings
            )
            `shouldBe` Just [Money JPY 50000]
    it "FR-CLR-004 rejects an over-allocating correction through the domain" $ do
        (sc, c) <- cleared
        correctClearing
            (envOn 5)
            (committedState c)
            (CorrectClearingRequest (responseClearing (committedResponse c)) (corrected sc 100001) "誤り")
            `shouldSatisfy` isRejected
    it "reports an unknown clearing and an empty reason at once" $ do
        (sc, c) <- cleared
        requestErrors
            ( correctClearing
                (envOn 5)
                (committedState c)
                (CorrectClearingRequest "CLR-00000000" (corrected sc 1) "")
            )
            `shouldBe` [UnknownReference "CLR-00000000", EmptyReason "reason"]
