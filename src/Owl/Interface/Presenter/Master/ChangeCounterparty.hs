-- | プレゼンター：取引先の変更（FR-MST-004 AC-095）の応答。
module Owl.Interface.Presenter.Master.ChangeCounterparty
    ( presentChangeCounterparty
    )
where

import Owl.Application.Port.Master.ChangeCounterparty (ChangeCounterpartyResponse (..))
import Owl.Interface.Catalog.Language (Language)
import Owl.Interface.Catalog.Master.ChangeCounterparty (changeCounterpartyDoneText)
import Owl.Interface.Presenter.Notice (Notice (..), Tone (..))


presentChangeCounterparty :: Language -> ChangeCounterpartyResponse -> Notice
presentChangeCounterparty lang (ChangeCounterpartyResponse x) = Notice Succeeded [changeCounterpartyDoneText lang x]
