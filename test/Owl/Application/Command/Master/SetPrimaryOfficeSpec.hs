-- | 主たる事業所の切替（FR-MST-001, MS1）。
module Owl.Application.Command.Master.SetPrimaryOfficeSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Env
import Owl.Application.Command.Master.SetPrimaryOffice
import Owl.Application.Port.Master.SetPrimaryOffice
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Domain.Book (bookOffices)
import Owl.Domain.Office (findAllOffices, isPrimary)
import Support.AppFixtures


spec :: Spec
spec = describe "setPrimaryOffice" $ do
    it "MS1 moves the primary office to another office, leaving exactly one" $ do
        (s, branch) <- withBranchOffice
        c <- expectCommitted (setPrimaryOffice (envOn 3) s (SetPrimaryOfficeRequest branch "本店移転"))
        let
            offices = bookOffices (committedState c)
        primaryOffice (committedState c) `shouldBe` branch
        length (filter isPrimary (findAllOffices offices)) `shouldBe` 1
    it "MS1 rejects the office that is already primary through the domain" $ do
        s <- bookCreated
        setPrimaryOffice (envOn 2) s (SetPrimaryOfficeRequest (primaryOffice s) "x")
            `shouldSatisfy` isRejected
    it "reports an empty reason" $ do
        (s, branch) <- withBranchOffice
        requestErrors (setPrimaryOffice (envOn 3) s (SetPrimaryOfficeRequest branch ""))
            `shouldBe` [EmptyReason "reason"]
