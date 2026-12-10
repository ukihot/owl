-- | プレゼンター：補助科目の使用停止（FR-MST-003 AC-096）の応答。
module Interface.Presenter.Chart.DeactivateSubaccount
    ( presentDeactivateSubaccount
    )
where

import Application.Port.Chart.DeactivateSubaccount (DeactivateSubaccountResponse (..))
import Interface.Catalog.Chart.DeactivateSubaccount (deactivateSubaccountDoneText)
import Interface.Catalog.Language (Language)
import Interface.Presenter.Notice (Notice (..), Tone (..))


presentDeactivateSubaccount :: Language -> DeactivateSubaccountResponse -> Notice
presentDeactivateSubaccount lang (DeactivateSubaccountResponse x) = Notice Succeeded [deactivateSubaccountDoneText lang x]
