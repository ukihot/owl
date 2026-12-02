-- | 消込の取消（FR-CLR-009）。
module Owl.Application.Command.Clearing.CancelClearingSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Clearing.CancelClearing
import Owl.Application.Command.Env
import Owl.Application.Port.Clearing.CancelClearing
import Owl.Application.Port.Clearing.RecordClearing (RecordClearingResponse (..))
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Application.Port.Resolve.Reference (resolveClearing)
import Owl.Domain.Book
import Owl.Domain.Clearing (ClearingStatus (..), clearingStatus, findClearing)
import Support.AppFixtures


spec :: Spec
spec = describe "cancelClearing" $ do
    it "cancels the clearing and keeps it as history with the reason" $ do
        (_, c) <- cleared
        let
            st = committedState c
            ref = responseClearing (committedResponse c)
        done <- expectCommitted (cancelClearing (envOn 5) st (CancelClearingRequest ref "別の債務への支払"))
        i <- expectResolved (resolveClearing (bookClearing (committedState done)) ref)
        clearingStatus <$> findClearing i (bookClearing (committedState done))
            `shouldSatisfy` \case Just (Cancelled _) -> True; _ -> False
    it "rejects cancelling twice through the domain" $ do
        (_, c) <- cleared
        let
            ref = responseClearing (committedResponse c)
        done <-
            expectCommitted (cancelClearing (envOn 5) (committedState c) (CancelClearingRequest ref "誤り"))
        cancelClearing (envOn 6) (committedState done) (CancelClearingRequest ref "誤り")
            `shouldSatisfy` isRejected
    it "rejects an empty reason, naming the field" $ do
        (_, c) <- cleared
        requestErrors
            ( cancelClearing
                (envOn 5)
                (committedState c)
                (CancelClearingRequest (responseClearing (committedResponse c)) "")
            )
            `shouldBe` [EmptyReason "reason"]
    it "rejects an unknown clearing" $ do
        (_, c) <- cleared
        requestErrors
            (cancelClearing (envOn 5) (committedState c) (CancelClearingRequest "CLR-00000000" "誤り"))
            `shouldBe` [UnknownReference "CLR-00000000"]
