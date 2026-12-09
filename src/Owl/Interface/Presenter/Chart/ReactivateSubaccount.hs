-- | プレゼンター：補助科目の使用再開（FR-MST-003 AC-096）の応答。
module Owl.Interface.Presenter.Chart.ReactivateSubaccount
    ( presentReactivateSubaccount
    )
where

import Owl.Application.Port.Chart.ReactivateSubaccount (ReactivateSubaccountResponse (..))
import Owl.Interface.Catalog.Chart.ReactivateSubaccount (reactivateSubaccountDoneText)
import Owl.Interface.Catalog.Language (Language)
import Owl.Interface.Presenter.Notice (Notice (..), Tone (..))


presentReactivateSubaccount :: Language -> ReactivateSubaccountResponse -> Notice
presentReactivateSubaccount lang (ReactivateSubaccountResponse x) = Notice Succeeded [reactivateSubaccountDoneText lang x]
