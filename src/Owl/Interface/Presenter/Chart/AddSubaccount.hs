-- | プレゼンター：補助科目の追加（FR-MST-003）の応答。
module Owl.Interface.Presenter.Chart.AddSubaccount
    ( presentAddSubaccount
    )
where

import Owl.Application.Port.Chart.AddSubaccount (AddSubaccountResponse (..))
import Owl.Interface.Catalog.Chart.AddSubaccount (addSubaccountDoneText)
import Owl.Interface.Catalog.Language (Language)
import Owl.Interface.Presenter.Notice (Notice (..), Tone (..))


presentAddSubaccount :: Language -> AddSubaccountResponse -> Notice
presentAddSubaccount lang (AddSubaccountResponse x) = Notice Succeeded [addSubaccountDoneText lang x]
