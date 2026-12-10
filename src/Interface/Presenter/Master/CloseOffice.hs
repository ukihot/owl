-- | プレゼンター：拠点の閉鎖（FR-MST-001）の応答。
module Interface.Presenter.Master.CloseOffice
    ( presentCloseOffice
    )
where

import Application.Port.Master.CloseOffice (CloseOfficeResponse (..))
import Interface.Catalog.Language (Language)
import Interface.Catalog.Master.CloseOffice (closeOfficeDoneText)
import Interface.Presenter.Notice (Notice (..), Tone (..))


presentCloseOffice :: Language -> CloseOfficeResponse -> Notice
presentCloseOffice lang (CloseOfficeResponse x) = Notice Succeeded [closeOfficeDoneText lang x]
