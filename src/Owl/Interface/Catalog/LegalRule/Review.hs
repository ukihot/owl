-- | 文言：法令の規則の確認状態と版（設計書 6.19.3、FR-RUL-006）。
module Owl.Interface.Catalog.LegalRule.Review
    ( reviewText
    , ruleRefText
    )
where

import Data.Text (Text)

import Data.Text qualified as T

import Owl.Domain.LegalRule (ReviewStatus (..), RuleId, RuleVersion, ruleIdText, ruleVersionNumber)
import Owl.Interface.Catalog.Language (Language (..))


-- | 確認状態。専門家のレビュー済みでなければ、必ず「専門家のレビュー前」を含める。
reviewText :: Language -> ReviewStatus -> Text
reviewText = \case
    English -> \case
        Draft -> "draft rule, before professional review"
        PrimarySourceChecked -> "checked against primary sources, before professional review"
        ProfessionalReviewed reviewer on -> "reviewed by a professional (" <> reviewer <> ", " <> T.show on <> ")"
    Japanese -> \case
        Draft -> "規則が下書き・専門家のレビュー前"
        PrimarySourceChecked -> "一次資料の確認済み・専門家のレビュー前"
        ProfessionalReviewed reviewer on -> "専門家のレビュー済み（" <> reviewer <> "・" <> T.show on <> "）"


-- | 判定に使った規則と版。
ruleRefText :: Language -> RuleId -> RuleVersion -> Text
ruleRefText = \case
    English -> \i v -> ruleIdText i <> " version " <> number v
    Japanese -> \i v -> ruleIdText i <> " 第 " <> number v <> " 版"
    where
        number = T.show . ruleVersionNumber
