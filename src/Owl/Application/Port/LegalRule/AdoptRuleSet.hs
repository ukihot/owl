-- | 法令の規則の組の採用（FR-RUL-001, FR-RUL-005）：リクエストとレスポンス（Port）。
module Owl.Application.Port.LegalRule.AdoptRuleSet
    ( AdoptRuleSetRequest (..)
    , AdoptRuleSetResponse (..)
    )
where

import Data.Text (Text)

import Owl.Domain.LegalRule (RuleSet)


-- | 採用する規則の組。同梱のデータを読んで検査するのは Infrastructure の責務。
newtype AdoptRuleSetRequest = AdoptRuleSetRequest {arRuleSet :: RuleSet}
    deriving stock (Eq, Show)


data AdoptRuleSetResponse = AdoptRuleSetResponse
    { responseRuleSetVersion :: Text
    , responseRuleCount :: Int
    }
    deriving stock (Eq, Show)
