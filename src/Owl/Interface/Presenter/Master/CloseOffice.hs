-- | プレゼンター：部署の閉鎖（FR-MST-001）の応答。
module Owl.Interface.Presenter.Master.CloseOffice
    ( presentCloseOffice
    )
where

import Owl.Application.Port.Master.CloseOffice (CloseOfficeResponse (..))
import Owl.Interface.Catalog.Language (Language)
import Owl.Interface.Catalog.Master.CloseOffice (closeOfficeDoneText)
import Owl.Interface.Presenter.Notice (Notice (..), Tone (..))


presentCloseOffice :: Language -> CloseOfficeResponse -> Notice
presentCloseOffice lang (CloseOfficeResponse x) = Notice Succeeded [closeOfficeDoneText lang x]
