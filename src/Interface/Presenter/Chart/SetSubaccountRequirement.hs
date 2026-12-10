-- | プレゼンター：補助科目の指定（FR-MST-003）の応答。
module Interface.Presenter.Chart.SetSubaccountRequirement
    ( presentSetSubaccountRequirement
    )
where

import Application.Port.Chart.SetSubaccountRequirement (SetSubaccountRequirementResponse (..))
import Interface.Catalog.Chart.SetSubaccountRequirement (setSubaccountRequirementDoneText)
import Interface.Catalog.Language (Language)
import Interface.Presenter.Notice (Notice (..), Tone (..))


presentSetSubaccountRequirement :: Language -> SetSubaccountRequirementResponse -> Notice
presentSetSubaccountRequirement lang (SetSubaccountRequirementResponse x) = Notice Succeeded [setSubaccountRequirementDoneText lang x]
