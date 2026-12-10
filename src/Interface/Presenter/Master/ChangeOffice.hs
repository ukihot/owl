-- | プレゼンター：拠点の変更（FR-MST-001）の応答。
module Interface.Presenter.Master.ChangeOffice
    ( presentChangeOffice
    )
where

import Application.Port.Master.ChangeOffice (ChangeOfficeResponse (..))
import Interface.Catalog.Language (Language)
import Interface.Catalog.Master.ChangeOffice (changeOfficeDoneText)
import Interface.Presenter.Notice (Notice (..), Tone (..))


presentChangeOffice :: Language -> ChangeOfficeResponse -> Notice
presentChangeOffice lang (ChangeOfficeResponse x) = Notice Succeeded [changeOfficeDoneText lang x]
