-- | プレゼンター：取引先の追加（FR-MST-004）の応答。
module Owl.Interface.Presenter.Master.RegisterCounterparty
    ( presentRegisterCounterparty
    )
where

import Owl.Application.Port.Master.RegisterCounterparty (RegisterCounterpartyResponse (..))
import Owl.Interface.Catalog.Language (Language)
import Owl.Interface.Catalog.Master.RegisterCounterparty (registerCounterpartyDoneText)
import Owl.Interface.Presenter.Notice (Notice (..), Tone (..))


presentRegisterCounterparty :: Language -> RegisterCounterpartyResponse -> Notice
presentRegisterCounterparty lang (RegisterCounterpartyResponse x) = Notice Succeeded [registerCounterpartyDoneText lang x]
