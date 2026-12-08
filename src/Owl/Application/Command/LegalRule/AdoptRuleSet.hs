{- | 法令の規則の組の採用（FR-RUL-001, FR-RUL-004, FR-RUL-005）。

規則の内容の写しを正本に記録し、同梱のデータが更新されても過去の判定を記録した版で再現できるようにする。
-}
module Owl.Application.Command.LegalRule.AdoptRuleSet
    ( adoptRuleSet
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.LegalRule.AdoptRuleSet
import Owl.Domain.Book (BookCommand (..), BookState)
import Owl.Domain.LegalRule
    ( LegalRuleCommand (..)
    , ruleSetRules
    , ruleSetVersion
    , ruleSetVersionText
    )


adoptRuleSet
    :: CommandEnv -> BookState -> AdoptRuleSetRequest -> Either AppError (Committed AdoptRuleSetResponse)
adoptRuleSet env state (AdoptRuleSetRequest set) = do
    committed <- commitCommands env state (WriteLegalRules (AdoptRuleSet set) :| [])
    pure
        ( respond
            committed
            (const (AdoptRuleSetResponse (ruleSetVersionText (ruleSetVersion set)) (length (ruleSetRules set))))
        )
