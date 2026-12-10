-- | プレゼンター：取引先の変更（FR-MST-004 AC-095）の応答。
module Interface.Presenter.Master.ChangeCounterparty
    ( presentChangeCounterparty
    )
where

import Application.Port.Master.ChangeCounterparty (ChangeCounterpartyResponse (..))
import Interface.Catalog.Language (Language)
import Interface.Catalog.Master.ChangeCounterparty (changeCounterpartyDoneText)
import Interface.Presenter.Notice (Notice (..), Tone (..))


presentChangeCounterparty :: Language -> ChangeCounterpartyResponse -> Notice
presentChangeCounterparty lang (ChangeCounterpartyResponse x) = Notice Succeeded [changeCounterpartyDoneText lang x]
