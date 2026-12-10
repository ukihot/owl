-- | プレゼンター：科目の追加（FR-ACC-001 FR-MST-002）の応答。
module Interface.Presenter.Chart.AddAccount
    ( presentAddAccount
    )
where

import Application.Port.Chart.AddAccount (AddAccountResponse (..))
import Interface.Catalog.Chart.AddAccount (addAccountDoneText)
import Interface.Catalog.Language (Language)
import Interface.Presenter.Notice (Notice (..), Tone (..))


presentAddAccount :: Language -> AddAccountResponse -> Notice
presentAddAccount lang (AddAccountResponse x) = Notice Succeeded [addAccountDoneText lang x]
