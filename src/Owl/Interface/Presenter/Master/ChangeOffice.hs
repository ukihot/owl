-- | プレゼンター：部署の変更（FR-MST-001）の応答。
module Owl.Interface.Presenter.Master.ChangeOffice
    ( presentChangeOffice
    )
where

import Owl.Application.Port.Master.ChangeOffice (ChangeOfficeResponse (..))
import Owl.Interface.Catalog.Language (Language)
import Owl.Interface.Catalog.Master.ChangeOffice (changeOfficeDoneText)
import Owl.Interface.Presenter.Notice (Notice (..), Tone (..))


presentChangeOffice :: Language -> ChangeOfficeResponse -> Notice
presentChangeOffice lang (ChangeOfficeResponse x) = Notice Succeeded [changeOfficeDoneText lang x]
