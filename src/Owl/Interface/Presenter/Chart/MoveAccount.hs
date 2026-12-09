-- | プレゼンター：科目の移動（FR-ACC-003 FR-MST-002）の応答。
module Owl.Interface.Presenter.Chart.MoveAccount
    ( presentMoveAccount
    )
where

import Owl.Application.Port.Chart.MoveAccount (MoveAccountResponse (..))
import Owl.Interface.Catalog.Chart.MoveAccount (moveAccountDoneText)
import Owl.Interface.Catalog.Language (Language)
import Owl.Interface.Presenter.Notice (Notice (..), Tone (..))


presentMoveAccount :: Language -> MoveAccountResponse -> Notice
presentMoveAccount lang (MoveAccountResponse x) = Notice Succeeded [moveAccountDoneText lang x]
