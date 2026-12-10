-- | プレゼンター：科目の使用停止（FR-ACC-004 AC-096）の応答。
module Interface.Presenter.Chart.DeactivateAccount
    ( presentDeactivateAccount
    )
where

import Application.Port.Chart.DeactivateAccount (DeactivateAccountResponse (..))
import Interface.Catalog.Chart.DeactivateAccount (deactivateAccountDoneText)
import Interface.Catalog.Language (Language)
import Interface.Presenter.Notice (Notice (..), Tone (..))


presentDeactivateAccount :: Language -> DeactivateAccountResponse -> Notice
presentDeactivateAccount lang (DeactivateAccountResponse x) = Notice Succeeded [deactivateAccountDoneText lang x]
