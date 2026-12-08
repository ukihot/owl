-- | プレゼンター：判定の根拠となった規則の確認状態（FR-RUL-006、設計書 6.19.3）。
module Owl.Interface.Presenter.LegalRule.ReviewSpec (spec) where

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Test.Hspec

import Data.Text qualified as T

import Owl.Domain.LegalRule
    ( LegalRuleRef (..)
    , ReviewStatus (..)
    , RuleId
    , RuleVersion
    , mkRuleId
    , mkRuleVersion
    )
import Owl.Interface.Catalog.Language (Language (..))
import Owl.Interface.Presenter.LegalRule.Review
import Support.Fixtures (day)


rid :: RuleId
rid = fromMaybe (error "fixture rule id") (mkRuleId "retention.test")


ver :: RuleVersion
ver = fromMaybe (error "fixture version") (mkRuleVersion 3)


reviewOf :: Language -> ReviewStatus -> Text
reviewOf lang status = basisReview (presentRuleBasis lang (LegalRuleRef rid ver status))


reviewed :: ReviewStatus
reviewed = ProfessionalReviewed "山田税理士事務所" (day 2027 1 4)


-- | 専門家のレビュー前を示す語。
beforeReview :: Language -> Text
beforeReview = \case
    English -> "before professional review"
    Japanese -> "専門家のレビュー前"


spec :: Spec
spec = describe "presentRuleBasis" $ do
    it "FR-RUL-006 marks a rule checked against primary sources as before professional review" $ do
        reviewOf Japanese PrimarySourceChecked `shouldBe` "一次資料の確認済み・専門家のレビュー前"
        reviewOf English PrimarySourceChecked
            `shouldBe` "checked against primary sources, before professional review"
    it "FR-RUL-006 marks a draft rule as a draft and before professional review" $ do
        reviewOf Japanese Draft `shouldBe` "規則が下書き・専門家のレビュー前"
        reviewOf English Draft `shouldBe` "draft rule, before professional review"
    it "FR-RUL-003 names who reviewed the rule and when" $ do
        reviewOf Japanese reviewed `shouldBe` "専門家のレビュー済み（山田税理士事務所・2027-01-04）"
        reviewOf English reviewed `shouldBe` "reviewed by a professional (山田税理士事務所, 2027-01-04)"
    it "FR-RUL-006 never omits the before-review mark unless a professional reviewed the rule" $
        sequence_
            [ (lang, status, beforeReview lang `T.isInfixOf` reviewOf lang status)
                `shouldBe` (lang, status, status /= reviewed)
            | lang <- [English, Japanese]
            , status <- [Draft, PrimarySourceChecked, reviewed]
            ]
    it "FR-RUL-006 does not word any status as a guarantee or an official certification" $
        sequence_
            [ (word, reviewOf lang status) `shouldNotSatisfy` (T.isInfixOf word . T.toLower . snd)
            | lang <- [English, Japanese]
            , status <- [Draft, PrimarySourceChecked, reviewed]
            , word <- ["保証", "認定", "適法", "guarantee", "certif", "approved by"]
            ]
    it "names the rule and its version" $ do
        basisRule (presentRuleBasis Japanese (LegalRuleRef rid ver Draft)) `shouldBe` "retention.test 第 3 版"
        basisRule (presentRuleBasis English (LegalRuleRef rid ver Draft))
            `shouldBe` "retention.test version 3"
