-- | プレゼンター：取引先の使用停止（FR-MST-004 AC-096）の応答。
module Owl.Interface.Presenter.Master.DeactivateCounterparty
    ( presentDeactivateCounterparty
    )
where

import Owl.Application.Port.Master.DeactivateCounterparty (DeactivateCounterpartyResponse (..))
import Owl.Interface.Catalog.Language (Language)
import Owl.Interface.Catalog.Master.DeactivateCounterparty (deactivateCounterpartyDoneText)
import Owl.Interface.Presenter.Notice (Notice (..), Tone (..))


presentDeactivateCounterparty :: Language -> DeactivateCounterpartyResponse -> Notice
presentDeactivateCounterparty lang (DeactivateCounterpartyResponse x) = Notice Succeeded [deactivateCounterpartyDoneText lang x]
