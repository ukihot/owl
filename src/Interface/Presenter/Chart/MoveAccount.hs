-- | プレゼンター：科目の移動（FR-ACC-003 FR-MST-002）の応答。
module Interface.Presenter.Chart.MoveAccount
    ( presentMoveAccount
    )
where

import Application.Port.Chart.MoveAccount (MoveAccountResponse (..))
import Interface.Catalog.Chart.MoveAccount (moveAccountDoneText)
import Interface.Catalog.Language (Language)
import Interface.Presenter.Notice (Notice (..), Tone (..))


presentMoveAccount :: Language -> MoveAccountResponse -> Notice
presentMoveAccount lang (MoveAccountResponse x) = Notice Succeeded [moveAccountDoneText lang x]
