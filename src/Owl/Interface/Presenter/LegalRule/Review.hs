{- | プレゼンター：法令に基づく判定の根拠となった規則（設計書 6.19.3、FR-RUL-006）。

判定を表示する画面は、この行を通して規則と確認状態を示す。確認状態は省略できない。
-}
module Owl.Interface.Presenter.LegalRule.Review
    ( RuleBasisRow (..)
    , presentRuleBasis
    )
where

import Data.Text (Text)

import Owl.Domain.LegalRule (LegalRuleRef (..))
import Owl.Interface.Catalog.Language (Language)
import Owl.Interface.Catalog.LegalRule.Review (reviewText, ruleRefText)


data RuleBasisRow = RuleBasisRow
    { basisRule :: Text
    , basisReview :: Text
    }
    deriving stock (Eq, Show)


presentRuleBasis :: Language -> LegalRuleRef -> RuleBasisRow
presentRuleBasis lang (LegalRuleRef i v status) = RuleBasisRow (ruleRefText lang i v) (reviewText lang status)
