-- | プレゼンター：部署の追加（FR-MST-001）の応答。
module Owl.Interface.Presenter.Master.RegisterOffice
    ( presentRegisterOffice
    )
where

import Owl.Application.Port.Master.RegisterOffice (RegisterOfficeResponse (..))
import Owl.Interface.Catalog.Language (Language)
import Owl.Interface.Catalog.Master.RegisterOffice (registerOfficeDoneText)
import Owl.Interface.Presenter.Notice (Notice (..), Tone (..))


presentRegisterOffice :: Language -> RegisterOfficeResponse -> Notice
presentRegisterOffice lang (RegisterOfficeResponse x) = Notice Succeeded [registerOfficeDoneText lang x]
