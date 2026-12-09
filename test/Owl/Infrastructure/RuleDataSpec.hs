-- | 同梱する規則のデータの読込と検査（設計書 6.19.1・13.10, FR-RUL-002）。
module Owl.Infrastructure.RuleDataSpec (spec) where

import Data.Data (dataTypeConstrs, dataTypeOf, showConstr, toConstr)
import Data.Either (isLeft)
import Data.List (sort)
import Data.Maybe (isJust)
import System.FilePath ((</>))
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Owl.Domain.Evidence (AcquisitionMethod (..), DocumentKind (..))
import Owl.Domain.LegalRule
import Owl.Infrastructure.RuleData
import Support.Rules (bundledRule, bundledRules)
import Support.TempDir (withTempDir)


minimal :: T.Text
minimal =
    T.unlines
        [ "id = \"test.flag\""
        , "version = 1"
        , "review = \"draft\""
        , "evaluator = 1"
        , "[effective]"
        , "enacted-on = 2024-01-01"
        , "applies-from = 2024-01-01"
        , "[value]"
        , "kind = \"flag\""
        , "flag = true"
        , "[source]"
        , "authority = \"国税庁\""
        , "title = \"資料\""
        , "url = \"https://www.nta.go.jp/a\""
        , "published-on = 2024-01-01"
        , "provision = \"第1条\""
        ]


spec :: Spec
spec = do
    describe "13.10 FR-RUL-002 同梱する規則のデータ" $ do
        it
            "loads every bundled rule as one validated set (sources, verification dates, value ranges, no duplicate versions)"
            $ do
                set <- bundledRules
                ruleSetVersionText (ruleSetVersion set) `shouldBe` "jp-2026.12"
                length (ruleSetRules set) `shouldSatisfy` (> 0)
        it
            "gives every primary-source-checked rule a verification date and an e-Gov / NTA / MOF https source"
            $ do
                set <- bundledRules
                let
                    checked = [r | r <- ruleSetRules set, review r == PrimarySourceChecked]
                checked `shouldSatisfy` (not . null)
                [ruleIdText (ruleId r) | r <- checked, not (isJust (verifiedOn (source r)))] `shouldBe` []
                [ruleIdText (ruleId r) | r <- ruleSetRules set, not (T.isPrefixOf "https://" (url (source r)))]
                    `shouldBe` []
        it "reads rates exactly from decimal strings (no binary floating point)" $ do
            two <- bundledRule "consumption-tax.special-two-tenths" 1
            value two `shouldBe` Percentage (4 / 5)
        it "keeps the unverified 10-million search exemption as a draft without a verification date" $ do
            old <- bundledRule "etx.search-exemption.sales-limit" 1
            review old `shouldBe` Draft
            verifiedOn (source old) `shouldBe` Nothing

    describe "規則のファイルの検査" $ do
        it "decodes a minimal rule" $
            fmap ruleIdText (ruleId <$> decodeRule minimal) `shouldBe` Right "test.flag"
        it "rejects an unknown key instead of ignoring it" $
            decodeRule (minimal <> "unexpected = 1\n") `shouldSatisfy` isLeft
        it "rejects an unknown value kind" $
            decodeRule (T.replace "kind = \"flag\"" "kind = \"ratio\"" minimal) `shouldSatisfy` isLeft
        it "rejects a malformed decimal rate" $
            decodeRule
                (T.replace "kind = \"flag\"\nflag = true" "kind = \"percentage\"\nrate = \"0.8.1\"" minimal)
                `shouldSatisfy` isLeft
        it "rejects an invalid rule id" $
            decodeRule (T.replace "test.flag" "Test..Flag" minimal) `shouldSatisfy` isLeft
        it "rejects a file whose name does not match its rule id and version" $
            withTempDir \dir -> do
                writeUtf8 (dir </> "rule-set.toml") "version = \"t-1\"\n"
                writeUtf8 (dir </> "test.other@1.toml") minimal
                loaded <- loadRuleSet dir
                case loaded of
                    Left (RuleFileNameMismatch _ _ _) -> pure ()
                    other -> expectationFailure ("expected a name mismatch, got " <> show other)
        it "rejects a set whose rules fail validation (a checked rule without a verification date)" $
            withTempDir \dir -> do
                writeUtf8 (dir </> "rule-set.toml") "version = \"t-1\"\n"
                writeUtf8 (dir </> "test.flag@1.toml") (T.replace "\"draft\"" "\"primary-source-checked\"" minimal)
                loaded <- loadRuleSet dir
                case loaded of
                    Left (RuleSetInvalid errors) -> errors `shouldSatisfy` (not . null)
                    other -> expectationFailure ("expected an invalid set, got " <> show other)
        it "6.19.1 reads the document kinds and acquisition methods a rule applies to" $
            fmap
                appliesTo
                ( decodeRule
                    ( withTarget
                        "documents = [\"invoice\", \"receipt\"]\nacquisitions = [\"email-attachment\", \"e-invoice\"]"
                    )
                )
                `shouldBe` Right (Applicability [IndividualBusiness] [Invoice, Receipt] [EmailAttachment, EInvoice])
        it "rejects an unknown document kind and an unknown acquisition method" $ do
            decodeRule (withTarget "documents = [\"bill\"]") `shouldSatisfy` isLeft
            decodeRule (withTarget "acquisitions = [\"fax\"]") `shouldSatisfy` isLeft
        it "names every document kind and acquisition method except the free-text ones" $ do
            map (showConstr . toConstr . snd) documentKindNames
                `shouldBe` [ n
                           | c <- dataTypeConstrs (dataTypeOf Invoice)
                           , let
                                n = showConstr c
                           , n /= "OtherBusinessDocument"
                           ]
            map (showConstr . toConstr . snd) acquisitionMethodNames
                `shouldBe` [ n
                           | c <- dataTypeConstrs (dataTypeOf PaperOriginal)
                           , let
                                n = showConstr c
                           , n /= "OtherAcquisition"
                           ]
        it "loads the files of a folder in name order" $
            withTempDir \dir -> do
                writeUtf8 (dir </> "rule-set.toml") "version = \"t-1\"\n"
                writeUtf8 (dir </> "test.flag@1.toml") minimal
                writeUtf8 (dir </> "test.flag@2.toml") (T.replace "version = 1" "version = 2" minimal)
                loaded <- loadRuleSet dir
                fmap (sort . map (ruleVersionNumber . ruleVersion) . ruleSetRules) loaded `shouldBe` Right [1, 2]


-- | 個人事業者に限定し、追加の対象の行を足した最小の規則。
withTarget :: T.Text -> T.Text
withTarget extra = minimal <> "[applies-to]\ntaxpayers = [\"individual\"]\n" <> extra <> "\n"


writeUtf8 :: FilePath -> T.Text -> IO ()
writeUtf8 path = BS.writeFile path . TE.encodeUtf8
