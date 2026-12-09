-- | プレゼンター：科目の変更（FR-ACC-003 FR-MST-002）の応答。
module Owl.Interface.Presenter.Chart.RenameAccount
    ( presentRenameAccount
    )
where

import Owl.Application.Port.Chart.RenameAccount (RenameAccountResponse (..))
import Owl.Interface.Catalog.Chart.RenameAccount (renameAccountDoneText)
import Owl.Interface.Catalog.Language (Language)
import Owl.Interface.Presenter.Notice (Notice (..), Tone (..))


presentRenameAccount :: Language -> RenameAccountResponse -> Notice
presentRenameAccount lang (RenameAccountResponse x) = Notice Succeeded [renameAccountDoneText lang x]
