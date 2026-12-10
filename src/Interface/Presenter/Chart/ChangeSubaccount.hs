-- | プレゼンター：補助科目の変更（FR-MST-003）の応答。
module Interface.Presenter.Chart.ChangeSubaccount
    ( presentChangeSubaccount
    )
where

import Application.Port.Chart.ChangeSubaccount (ChangeSubaccountResponse (..))
import Interface.Catalog.Chart.ChangeSubaccount (changeSubaccountDoneText)
import Interface.Catalog.Language (Language)
import Interface.Presenter.Notice (Notice (..), Tone (..))


presentChangeSubaccount :: Language -> ChangeSubaccountResponse -> Notice
presentChangeSubaccount lang (ChangeSubaccountResponse x) = Notice Succeeded [changeSubaccountDoneText lang x]
