-- | プレゼンター：取引先の使用再開（FR-MST-004 AC-096）の応答。
module Owl.Interface.Presenter.Master.ReactivateCounterparty
    ( presentReactivateCounterparty
    )
where

import Owl.Application.Port.Master.ReactivateCounterparty (ReactivateCounterpartyResponse (..))
import Owl.Interface.Catalog.Language (Language)
import Owl.Interface.Catalog.Master.ReactivateCounterparty (reactivateCounterpartyDoneText)
import Owl.Interface.Presenter.Notice (Notice (..), Tone (..))


presentReactivateCounterparty :: Language -> ReactivateCounterpartyResponse -> Notice
presentReactivateCounterparty lang (ReactivateCounterpartyResponse x) = Notice Succeeded [reactivateCounterpartyDoneText lang x]
