-- | プレゼンター：取引先の追加（FR-MST-004）の応答。
module Interface.Presenter.Master.RegisterCounterparty
    ( presentRegisterCounterparty
    )
where

import Application.Port.Master.RegisterCounterparty (RegisterCounterpartyResponse (..))
import Interface.Catalog.Language (Language)
import Interface.Catalog.Master.RegisterCounterparty (registerCounterpartyDoneText)
import Interface.Presenter.Notice (Notice (..), Tone (..))


presentRegisterCounterparty :: Language -> RegisterCounterpartyResponse -> Notice
presentRegisterCounterparty lang (RegisterCounterpartyResponse x) = Notice Succeeded [registerCounterpartyDoneText lang x]
