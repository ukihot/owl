-- | プレゼンター：補助科目の追加（FR-MST-003）の応答。
module Interface.Presenter.Chart.AddSubaccount
    ( presentAddSubaccount
    )
where

import Application.Port.Chart.AddSubaccount (AddSubaccountResponse (..))
import Interface.Catalog.Chart.AddSubaccount (addSubaccountDoneText)
import Interface.Catalog.Language (Language)
import Interface.Presenter.Notice (Notice (..), Tone (..))


presentAddSubaccount :: Language -> AddSubaccountResponse -> Notice
presentAddSubaccount lang (AddSubaccountResponse x) = Notice Succeeded [addSubaccountDoneText lang x]
