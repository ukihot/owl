-- | プレゼンター：主たる拠点の切替（FR-MST-001）の応答。
module Interface.Presenter.Master.SetPrimaryOffice
    ( presentSetPrimaryOffice
    )
where

import Application.Port.Master.SetPrimaryOffice (SetPrimaryOfficeResponse (..))
import Interface.Catalog.Language (Language)
import Interface.Catalog.Master.SetPrimaryOffice (setPrimaryOfficeDoneText)
import Interface.Presenter.Notice (Notice (..), Tone (..))


presentSetPrimaryOffice :: Language -> SetPrimaryOfficeResponse -> Notice
presentSetPrimaryOffice lang (SetPrimaryOfficeResponse x) = Notice Succeeded [setPrimaryOfficeDoneText lang x]
