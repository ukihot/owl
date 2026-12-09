-- | プレゼンター：科目の使用再開（FR-ACC-004 AC-096）の応答。
module Owl.Interface.Presenter.Chart.ReactivateAccount
    ( presentReactivateAccount
    )
where

import Owl.Application.Port.Chart.ReactivateAccount (ReactivateAccountResponse (..))
import Owl.Interface.Catalog.Chart.ReactivateAccount (reactivateAccountDoneText)
import Owl.Interface.Catalog.Language (Language)
import Owl.Interface.Presenter.Notice (Notice (..), Tone (..))


presentReactivateAccount :: Language -> ReactivateAccountResponse -> Notice
presentReactivateAccount lang (ReactivateAccountResponse x) = Notice Succeeded [reactivateAccountDoneText lang x]
