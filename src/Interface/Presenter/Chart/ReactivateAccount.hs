-- | プレゼンター：科目の使用再開（FR-ACC-004 AC-096）の応答。
module Interface.Presenter.Chart.ReactivateAccount
    ( presentReactivateAccount
    )
where

import Application.Port.Chart.ReactivateAccount (ReactivateAccountResponse (..))
import Interface.Catalog.Chart.ReactivateAccount (reactivateAccountDoneText)
import Interface.Catalog.Language (Language)
import Interface.Presenter.Notice (Notice (..), Tone (..))


presentReactivateAccount :: Language -> ReactivateAccountResponse -> Notice
presentReactivateAccount lang (ReactivateAccountResponse x) = Notice Succeeded [reactivateAccountDoneText lang x]
