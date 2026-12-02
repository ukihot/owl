-- | 取込プロファイルの定義（FR-IMP-007）。
module Owl.Application.Command.Ingestion.DefineImportProfileSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Env
import Owl.Application.Command.Ingestion.DefineImportProfile
import Owl.Application.Port.Ingestion.DefineImportProfile
import Owl.Domain.Book
import Support.AppFixtures

import Owl.Domain.Ingestion qualified as Ingestion


spec :: Spec
spec = describe "defineImportProfile" $ do
    it "FR-IMP-007 defines a new version each time under the same name" $ do
        s <- bookCreated
        first <-
            expectCommitted (defineImportProfile (envOn 2) s (DefineImportProfileRequest "bank" bankProfile))
        second <-
            expectCommitted
                (defineImportProfile (envOn 3) (committedState first) (DefineImportProfileRequest "bank" bankProfile))
        map responseProfile [committedResponse first, committedResponse second]
            `shouldBe` ["bank@1", "bank@2"]
        Ingestion.allProfiles (bookIngestion (committedState second))
            `shouldBe` [Ingestion.ProfileRef "bank" 1, Ingestion.ProfileRef "bank" 2]
    it "rejects an empty name through the domain" $ do
        s <- bookCreated
        defineImportProfile (envOn 2) s (DefineImportProfileRequest " " bankProfile)
            `shouldSatisfy` isRejected
