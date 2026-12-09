-- | プレゼンター：主たる部署の切替（FR-MST-001）の応答。
module Owl.Interface.Presenter.Master.SetPrimaryOffice
    ( presentSetPrimaryOffice
    )
where

import Owl.Application.Port.Master.SetPrimaryOffice (SetPrimaryOfficeResponse (..))
import Owl.Interface.Catalog.Language (Language)
import Owl.Interface.Catalog.Master.SetPrimaryOffice (setPrimaryOfficeDoneText)
import Owl.Interface.Presenter.Notice (Notice (..), Tone (..))


presentSetPrimaryOffice :: Language -> SetPrimaryOfficeResponse -> Notice
presentSetPrimaryOffice lang (SetPrimaryOfficeResponse x) = Notice Succeeded [setPrimaryOfficeDoneText lang x]
