{- | プレゼンター：法令に基づく判定の根拠となった規則（設計書 6.19.3、FR-RUL-006）。

判定を表示する画面は、この行を通して規則・出典・一次資料の確認を示す。根拠は省略できない。
-}
module Owl.Interface.Presenter.LegalRule.Review
    ( RuleBasisRow (..)
    , presentRuleBasis
    )
where

import Data.Text (Text)

import Owl.Domain.LegalRule (LegalRule (..), Source (..))
import Owl.Interface.Catalog.Language (Language)
import Owl.Interface.Catalog.LegalRule.Review (checkText, ruleRefText, sourceText)


data RuleBasisRow = RuleBasisRow
    { basisRule :: Text
    , basisSource :: Text
    , basisCheck :: Text
    }
    deriving stock (Eq, Show)


presentRuleBasis :: Language -> LegalRule -> RuleBasisRow
presentRuleBasis lang rule =
    RuleBasisRow
        { basisRule = ruleRefText lang (ruleId rule) (ruleVersion rule)
        , basisSource = sourceText lang (source rule)
        , basisCheck = checkText lang (review rule) (verifiedOn (source rule))
        }
