-- | 証憑の登録（FR-EVD-001, FR-EVD-002）。
module Owl.Application.Command.Evidence.RegisterEvidenceSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Env
import Owl.Application.Command.Evidence.RegisterEvidence
import Owl.Application.Port.Evidence.RegisterEvidence
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Application.Port.Resolve.Reference (resolveEvidence)
import Owl.Domain.Book
import Support.AppFixtures


spec :: Spec
spec = describe "registerEvidence" $ do
    it "registers evidence and responds with its id" $ do
        s <- bookCreated
        c <- expectCommitted (registerEvidence (envOn 2) s (evidenceRequest 'a'))
        fmap
            (const ())
            (resolveEvidence (bookEvidence (committedState c)) (responseEvidence (committedResponse c)))
            `shouldBe` Right ()
    it "rejects a malformed content hash before reaching the domain" $ do
        s <- bookCreated
        requestErrors (registerEvidence (envOn 2) s (evidenceRequest 'a') {efHash = "abc"})
            `shouldBe` [InvalidContentHash "abc"]
    it "rejects the same content twice through the domain (E1)" $ do
        s <- bookCreated
        c <- expectCommitted (registerEvidence (envOn 2) s (evidenceRequest 'a'))
        registerEvidence (envOn 3) (committedState c) (evidenceRequest 'a') `shouldSatisfy` isRejected
