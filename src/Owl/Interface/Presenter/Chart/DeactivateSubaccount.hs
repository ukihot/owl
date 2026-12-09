-- | プレゼンター：補助科目の使用停止（FR-MST-003 AC-096）の応答。
module Owl.Interface.Presenter.Chart.DeactivateSubaccount
    ( presentDeactivateSubaccount
    )
where

import Owl.Application.Port.Chart.DeactivateSubaccount (DeactivateSubaccountResponse (..))
import Owl.Interface.Catalog.Chart.DeactivateSubaccount (deactivateSubaccountDoneText)
import Owl.Interface.Catalog.Language (Language)
import Owl.Interface.Presenter.Notice (Notice (..), Tone (..))


presentDeactivateSubaccount :: Language -> DeactivateSubaccountResponse -> Notice
presentDeactivateSubaccount lang (DeactivateSubaccountResponse x) = Notice Succeeded [deactivateSubaccountDoneText lang x]
