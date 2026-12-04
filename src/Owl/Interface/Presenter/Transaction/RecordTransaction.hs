-- | プレゼンター：単純な取引の一括記録（要件 7.1）の応答。何が別々の記録として作られたかを示す（UX-006）。
module Owl.Interface.Presenter.Transaction.RecordTransaction
    ( presentRecorded
    )
where

import Owl.Application.Port.Transaction.RecordTransaction (RecordTransactionResponse (..))
import Owl.Interface.Presenter.Notice (Notice (..), Tone (..))


presentRecorded :: RecordTransactionResponse -> Notice
presentRecorded r =
    Notice
        Succeeded
        [ "Recorded fact "
            <> responseFact r
            <> ", decision "
            <> responseDecision r
            <> " and journal entry "
            <> responseEntry r
            <> if responsePosted r then " (posted)." else " (draft, not posted)."
        ]
