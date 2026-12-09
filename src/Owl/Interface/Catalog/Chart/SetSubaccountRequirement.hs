-- | 文言：補助科目の指定（FR-MST-003）。
module Owl.Interface.Catalog.Chart.SetSubaccountRequirement
    ( setSubaccountRequirementTitle
    , setSubaccountRequirementFieldLabel
    , setSubaccountRequirementDoneText
    )
where

import Data.Text (Text)

import Owl.Interface.Catalog.Language (Language (..))
import Owl.Interface.Controller.Chart.SetSubaccountRequirement (SetSubaccountRequirementField (..))


setSubaccountRequirementTitle :: Language -> Text
setSubaccountRequirementTitle = \case
    English -> "Sub-account requirement"
    Japanese -> "補助科目の指定"


setSubaccountRequirementFieldLabel :: Language -> SetSubaccountRequirementField -> Text
setSubaccountRequirementFieldLabel = \case
    English -> \case
        SetSubaccountRequirementAccount -> "Account"
        SetSubaccountRequirementRequired -> "Require a sub-account"
        SetSubaccountRequirementReason -> "Reason"
    Japanese -> \case
        SetSubaccountRequirementAccount -> "科目"
        SetSubaccountRequirementRequired -> "補助科目を必須にする"
        SetSubaccountRequirementReason -> "理由"


setSubaccountRequirementDoneText :: Language -> Text -> Text
setSubaccountRequirementDoneText = \case
    English -> \x -> "Changed whether account " <> x <> " requires a sub-account."
    Japanese -> \x -> "科目 " <> x <> " の補助科目の指定を変えました。"
