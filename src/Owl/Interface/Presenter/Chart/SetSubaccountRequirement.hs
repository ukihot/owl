-- | プレゼンター：補助科目の指定（FR-MST-003）の応答。
module Owl.Interface.Presenter.Chart.SetSubaccountRequirement
    ( presentSetSubaccountRequirement
    )
where

import Owl.Application.Port.Chart.SetSubaccountRequirement (SetSubaccountRequirementResponse (..))
import Owl.Interface.Catalog.Chart.SetSubaccountRequirement (setSubaccountRequirementDoneText)
import Owl.Interface.Catalog.Language (Language)
import Owl.Interface.Presenter.Notice (Notice (..), Tone (..))


presentSetSubaccountRequirement :: Language -> SetSubaccountRequirementResponse -> Notice
presentSetSubaccountRequirement lang (SetSubaccountRequirementResponse x) = Notice Succeeded [setSubaccountRequirementDoneText lang x]
