-- | 表示：外部形式への出力の注意と欠落（FR-EXP-006、UX-019）。
module Interface.Presenter.Export.ExportSpec (spec) where

import Test.Hspec

import Data.Text qualified as T

import Infrastructure.OpenBook (ExportFileError (..))
import Interface.Catalog.Language (Language (..))
import Interface.Presenter.Export.Export
import Query.Export


document :: ExportDocument
document =
    ExportDocument {
        documentKind = "journal"
        , documentFormat = ExportCsv
        , documentTable = Nothing
        , documentJson = Nothing
        , documentText = Nothing
        , documentRows = 4
        , documentOmissions =
            [OmissionDecisionRationale, OmissionRelations, OmissionEvidenceOriginals]
        }


spec :: Spec
spec = describe "presentExportWarnings" do
    it "FR-EXP-006 FR-INT-003 states plaintext, copy-not-original and every omission in both languages" do
        let
            english = presentExportWarnings English document
            japanese = presentExportWarnings Japanese document
        length english `shouldBe` 5
        length japanese `shouldBe` 5
        english `shouldSatisfy` any (T.isInfixOf "not the original")
        english `shouldSatisfy` any (T.isInfixOf "plaintext")
        japanese `shouldSatisfy` any (T.isInfixOf "正本ではありません")
        japanese `shouldSatisfy` any (T.isInfixOf "平文")
        japanese `shouldSatisfy` all (\line -> any (`T.isInfixOf` line) ["欠落", "写し", "平文"])
    it "explains refusal to overwrite with the path" do
        presentExportFileError Japanese (OutputExists "journal.csv")
            `shouldSatisfy` T.isInfixOf "journal.csv"
        presentExportError English NoFinalizedReport
            `shouldSatisfy` T.isInfixOf "finalized"
