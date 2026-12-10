-- | プレゼンター：拠点の追加（FR-MST-001）の応答。
module Interface.Presenter.Master.RegisterOffice
    ( presentRegisterOffice
    )
where

import Application.Port.Master.RegisterOffice (RegisterOfficeResponse (..))
import Interface.Catalog.Language (Language)
import Interface.Catalog.Master.RegisterOffice (registerOfficeDoneText)
import Interface.Presenter.Notice (Notice (..), Tone (..))


presentRegisterOffice :: Language -> RegisterOfficeResponse -> Notice
presentRegisterOffice lang (RegisterOfficeResponse x) = Notice Succeeded [registerOfficeDoneText lang x]
