-- | プレゼンター：科目の使用停止（FR-ACC-004 AC-096）の応答。
module Owl.Interface.Presenter.Chart.DeactivateAccount
    ( presentDeactivateAccount
    )
where

import Owl.Application.Port.Chart.DeactivateAccount (DeactivateAccountResponse (..))
import Owl.Interface.Catalog.Chart.DeactivateAccount (deactivateAccountDoneText)
import Owl.Interface.Catalog.Language (Language)
import Owl.Interface.Presenter.Notice (Notice (..), Tone (..))


presentDeactivateAccount :: Language -> DeactivateAccountResponse -> Notice
presentDeactivateAccount lang (DeactivateAccountResponse x) = Notice Succeeded [deactivateAccountDoneText lang x]
