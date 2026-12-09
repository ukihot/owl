-- | プレゼンター：補助科目の変更（FR-MST-003）の応答。
module Owl.Interface.Presenter.Chart.ChangeSubaccount
    ( presentChangeSubaccount
    )
where

import Owl.Application.Port.Chart.ChangeSubaccount (ChangeSubaccountResponse (..))
import Owl.Interface.Catalog.Chart.ChangeSubaccount (changeSubaccountDoneText)
import Owl.Interface.Catalog.Language (Language)
import Owl.Interface.Presenter.Notice (Notice (..), Tone (..))


presentChangeSubaccount :: Language -> ChangeSubaccountResponse -> Notice
presentChangeSubaccount lang (ChangeSubaccountResponse x) = Notice Succeeded [changeSubaccountDoneText lang x]
