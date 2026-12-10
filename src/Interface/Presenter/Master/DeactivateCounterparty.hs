-- | プレゼンター：取引先の使用停止（FR-MST-004 AC-096）の応答。
module Interface.Presenter.Master.DeactivateCounterparty
    ( presentDeactivateCounterparty
    )
where

import Application.Port.Master.DeactivateCounterparty (DeactivateCounterpartyResponse (..))
import Interface.Catalog.Language (Language)
import Interface.Catalog.Master.DeactivateCounterparty (deactivateCounterpartyDoneText)
import Interface.Presenter.Notice (Notice (..), Tone (..))


presentDeactivateCounterparty :: Language -> DeactivateCounterpartyResponse -> Notice
presentDeactivateCounterparty lang (DeactivateCounterpartyResponse x) = Notice Succeeded [deactivateCounterpartyDoneText lang x]
