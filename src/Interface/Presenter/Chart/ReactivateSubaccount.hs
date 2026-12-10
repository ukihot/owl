-- | プレゼンター：補助科目の使用再開（FR-MST-003 AC-096）の応答。
module Interface.Presenter.Chart.ReactivateSubaccount
    ( presentReactivateSubaccount
    )
where

import Application.Port.Chart.ReactivateSubaccount (ReactivateSubaccountResponse (..))
import Interface.Catalog.Chart.ReactivateSubaccount (reactivateSubaccountDoneText)
import Interface.Catalog.Language (Language)
import Interface.Presenter.Notice (Notice (..), Tone (..))


presentReactivateSubaccount :: Language -> ReactivateSubaccountResponse -> Notice
presentReactivateSubaccount lang (ReactivateSubaccountResponse x) = Notice Succeeded [reactivateSubaccountDoneText lang x]
