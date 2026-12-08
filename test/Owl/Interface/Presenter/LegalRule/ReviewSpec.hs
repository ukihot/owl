-- | プレゼンター：判定の根拠となった規則（FR-RUL-006、設計書 6.19.3）。
module Owl.Interface.Presenter.LegalRule.ReviewSpec (spec) where

import Test.Hspec

import Data.Text qualified as T

import Owl.Domain.LegalRule (LegalRule (..), ReviewStatus (..), Source (..), ruleSetRules)
import Owl.Interface.Catalog.Language (Language (..))
import Owl.Interface.Presenter.LegalRule.Review
import Support.AppFixtures (ruleSet)


-- | 国税庁「検証用の資料」第1条を 2026-12-01 に一次資料で確認した規則 test.rate 第 1 版。
checked :: LegalRule
checked = case ruleSetRules (ruleSet "test-2027.1" 1 0.2) of
    r : _ -> r
    [] -> error "fixture rule set is empty"


draft :: LegalRule
draft = checked {review = Draft, source = (source checked) {verifiedOn = Nothing}}


rows :: [RuleBasisRow]
rows = [presentRuleBasis lang r | lang <- [English, Japanese], r <- [checked, draft]]


spec :: Spec
spec = describe "presentRuleBasis" $ do
    it "FR-RUL-006 names the rule and its version" $ do
        basisRule (presentRuleBasis Japanese checked) `shouldBe` "test.rate 第 1 版"
        basisRule (presentRuleBasis English checked) `shouldBe` "test.rate version 1"
    it "FR-RUL-006 names the source: authority, title and provision" $ do
        basisSource (presentRuleBasis Japanese checked) `shouldBe` "国税庁「検証用の資料」第1条"
        basisSource (presentRuleBasis English checked) `shouldBe` "国税庁, 検証用の資料, 第1条"
    it "FR-RUL-006 shows the day the primary source was checked" $ do
        basisCheck (presentRuleBasis Japanese checked) `shouldBe` "一次資料で確認（2026-12-01）"
        basisCheck (presentRuleBasis English checked)
            `shouldBe` "checked against the primary source (2026-12-01)"
    it "FR-RUL-003 marks a judgement on a draft rule as needing review" $ do
        basisCheck (presentRuleBasis Japanese draft) `shouldBe` "規則が下書き（要確認）"
        basisCheck (presentRuleBasis English draft) `shouldBe` "draft rule (needs review)"
    it "DEC-032 never waits on a professional nor words a judgement as a guarantee or certification" $
        sequence_
            [ (word, row) `shouldNotSatisfy` (T.isInfixOf word . T.toLower . T.unwords . fields . snd)
            | row <- rows
            , word <- ["専門家", "税理士", "保証", "認定", "適法", "professional", "accountant", "guarantee", "certif"]
            ]
    where
        fields row = [basisRule row, basisSource row, basisCheck row]
