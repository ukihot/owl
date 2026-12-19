module Application.Command.Evidence.ImportOriginalSpec (spec) where

import Test.Hspec

import Application.Command.Env
import Application.Command.Evidence.ImportOriginal
import Application.Port.Evidence.ImportOriginal
import Support.AppFixtures (bookCreated, envOn, isRejected)

import Domain.Evidence qualified as E
import Domain.Storage qualified as S


spec :: Spec
spec = describe "acquireOriginal" do
    it "ST2 refuses an acquisition claiming verification on an unsupported provider" do
        state <- bookCreated
        identity <- maybe (fail "identity") pure (S.mkStorageIdentity "volume")
        let
            env = envOn 2
            disk = S.StorageInput S.LocalFilesystem identity mempty []
            acquisition = E.Acquisition E.ElectronicTransaction (envRecordedAt env) (envActor env) Nothing Nothing
            input =
                E.EvidenceInput
                    (freshId 5 env)
                    (E.hashContent "data")
                    4
                    "text/plain"
                    "invoice"
                    acquisition
                    E.Invoice
                    Nothing
            request = ImportOriginalRequest (freshId 4 env) input E.noDocumentFields disk (S.SealedLocator "sealed")
        isRejected (acquireOriginal env state request) `shouldBe` True
