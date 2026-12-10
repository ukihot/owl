-- | プレゼンター：取引先の使用再開（FR-MST-004 AC-096）の応答。
module Interface.Presenter.Master.ReactivateCounterparty
    ( presentReactivateCounterparty
    )
where

import Application.Port.Master.ReactivateCounterparty (ReactivateCounterpartyResponse (..))
import Interface.Catalog.Language (Language)
import Interface.Catalog.Master.ReactivateCounterparty (reactivateCounterpartyDoneText)
import Interface.Presenter.Notice (Notice (..), Tone (..))


presentReactivateCounterparty :: Language -> ReactivateCounterpartyResponse -> Notice
presentReactivateCounterparty lang (ReactivateCounterpartyResponse x) = Notice Succeeded [reactivateCounterpartyDoneText lang x]
