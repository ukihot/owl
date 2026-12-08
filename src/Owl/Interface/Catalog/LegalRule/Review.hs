-- | 文言：法令に基づく判定の根拠となった規則（設計書 6.19.3、FR-RUL-006）。
module Owl.Interface.Catalog.LegalRule.Review
    ( ruleRefText
    , sourceText
    , checkText
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.Text qualified as T

import Owl.Domain.LegalRule
    ( ReviewStatus (..)
    , RuleId
    , RuleVersion
    , Source (..)
    , ruleIdText
    , ruleVersionNumber
    )
import Owl.Interface.Catalog.Language (Language (..))


-- | 判定に使った規則と版。
ruleRefText :: Language -> RuleId -> RuleVersion -> Text
ruleRefText = \case
    English -> \i v -> ruleIdText i <> " version " <> number v
    Japanese -> \i v -> ruleIdText i <> " 第 " <> number v <> " 版"
    where
        number = T.show . ruleVersionNumber


-- | 出典：発行機関・資料名・該当条項。
sourceText :: Language -> Source -> Text
sourceText = \case
    English -> \s -> T.intercalate ", " [authority s, title s, provision s]
    Japanese -> \s -> authority s <> "「" <> title s <> "」" <> provision s


-- | 一次資料の確認（下書きは要確認）。確認日は分かるときだけ添える。
checkText :: Language -> ReviewStatus -> Maybe Day -> Text
checkText = \case
    English -> \cases
        Draft _ -> "draft rule (needs review)"
        PrimarySourceChecked on -> "checked against the primary source" <> foldMap (\d -> " (" <> T.show d <> ")") on
    Japanese -> \cases
        Draft _ -> "規則が下書き（要確認）"
        PrimarySourceChecked on -> "一次資料で確認" <> foldMap (\d -> "（" <> T.show d <> "）") on
