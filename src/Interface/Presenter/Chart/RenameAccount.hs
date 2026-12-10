-- | プレゼンター：科目の変更（FR-ACC-003 FR-MST-002）の応答。
module Interface.Presenter.Chart.RenameAccount
    ( presentRenameAccount
    )
where

import Application.Port.Chart.RenameAccount (RenameAccountResponse (..))
import Interface.Catalog.Chart.RenameAccount (renameAccountDoneText)
import Interface.Catalog.Language (Language)
import Interface.Presenter.Notice (Notice (..), Tone (..))


presentRenameAccount :: Language -> RenameAccountResponse -> Notice
presentRenameAccount lang (RenameAccountResponse x) = Notice Succeeded [renameAccountDoneText lang x]
