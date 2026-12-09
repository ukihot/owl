-- | プレゼンター：科目の追加（FR-ACC-001 FR-MST-002）の応答。
module Owl.Interface.Presenter.Chart.AddAccount
    ( presentAddAccount
    )
where

import Owl.Application.Port.Chart.AddAccount (AddAccountResponse (..))
import Owl.Interface.Catalog.Chart.AddAccount (addAccountDoneText)
import Owl.Interface.Catalog.Language (Language)
import Owl.Interface.Presenter.Notice (Notice (..), Tone (..))


presentAddAccount :: Language -> AddAccountResponse -> Notice
presentAddAccount lang (AddAccountResponse x) = Notice Succeeded [addAccountDoneText lang x]
