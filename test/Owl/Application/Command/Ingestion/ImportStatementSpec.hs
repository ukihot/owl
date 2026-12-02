-- | 外部明細の取込（FR-IMP-001〜006）。
module Owl.Application.Command.Ingestion.ImportStatementSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Env
import Owl.Application.Command.Ingestion.ImportStatement
import Owl.Application.Port.Ingestion.ImportStatement
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Application.Port.Resolve.Input (EvidenceFileRequest (..))
import Owl.Application.Port.Resolve.Reference
import Owl.Domain.Book
import Owl.Domain.Ingestion (ImportResult (..), RawRow (..), RowError (..))
import Support.AppFixtures

import Owl.Domain.Evidence qualified as Evidence
import Owl.Domain.Ingestion qualified as Ingestion


spec :: Spec
spec = describe "importStatement" $ do
    it "FR-IMP-001 FR-IMP-006 imports the rows as observations and registers the file as evidence" $ do
        s <- profiled
        c <- expectCommitted (importStatement (envOn 3) s (statementRequest statementRows))
        let
            later = committedState c
            response = committedResponse c
        responseImportResult response `shouldBe` ImportResult 2 2 0 0 0 []
        observations <-
            traverse (expectResolved . resolveObservation (bookIngestion later)) (responseObservations response)
        map Ingestion.observationRow
            <$> traverse (`Ingestion.findObservation` bookIngestion later) observations
            `shouldBe` Just [2, 3]
        evidence <- expectResolved (resolveEvidence (bookEvidence later) (responseImportEvidence response))
        (Evidence.evidenceKind <$> Evidence.findEvidence evidence (bookEvidence later))
            `shouldBe` Just Evidence.BankStatement
        batch <- expectResolved (resolveImport (bookIngestion later) (responseImport response))
        (Ingestion.batchProfile <$> Ingestion.findImport batch (bookIngestion later))
            `shouldBe` Just (Ingestion.ProfileRef "bank" 1)
    it "FR-IMP-004 reports unreadable rows in the result without rejecting the import" $ do
        s <- profiled
        c <-
            expectCommitted
                (importStatement (envOn 3) s (statementRequest (take 1 statementRows <> [RawRow ["bad"]])))
        responseImportResult (committedResponse c) `shouldSatisfy` \case ImportResult 2 1 0 0 1 [RowError 3 ["bad"] _] -> True; _ -> False
        length (responseObservations (committedResponse c)) `shouldBe` 1
    it "reports an invalid hash, an unknown profile, an unknown account and an invalid period at once" $ do
        s <- profiled
        let
            request =
                (statementRequest statementRows)
                    { isFile = (isFile (statementRequest statementRows)) {efHash = "x"}
                    , isProfile = "card"
                    , isAccount = "9999"
                    , isCoverage = Just (read "2027-03-01", read "2027-02-01")
                    }
        requestErrors (importStatement (envOn 3) s request)
            `shouldBe` [ InvalidContentHash "x"
                       , UnknownReference "card"
                       , UnknownAccountCode "9999"
                       , InvalidDateRange (read "2027-03-01") (read "2027-02-01")
                       ]
    it "uses the requested profile version and rejects a version that does not exist" $ do
        s <- profiled
        requestErrors (importStatement (envOn 3) s (statementRequest statementRows) {isProfile = "bank@2"})
            `shouldBe` [UnknownReference "bank@2"]
        requestErrors (importStatement (envOn 3) s (statementRequest statementRows) {isProfile = "bank@x"})
            `shouldBe` [MalformedReference "bank@x"]
    it "FR-IMP-003 rejects importing the same file twice through the domain" $ do
        (s, _) <- imported
        importStatement (envOn 4) s (statementRequest statementRows) `shouldSatisfy` isRejected
