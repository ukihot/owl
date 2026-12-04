-- | プレゼンター：単純な取引の一括記録（要件 7.1）の応答。何が別々の記録として作られたかを示す（UX-006）。
module Owl.Interface.Presenter.Transaction.RecordTransaction
    ( presentRecorded
    )
where

import Owl.Application.Port.Transaction.RecordTransaction (RecordTransactionResponse (..))
import Owl.Interface.Catalog.Language (Language)
import Owl.Interface.Catalog.Transaction.RecordTransaction (recordedText)
import Owl.Interface.Presenter.Notice (Notice (..), Tone (..))


presentRecorded :: Language -> RecordTransactionResponse -> Notice
presentRecorded lang r =
    Notice
        Succeeded
        [recordedText lang (responseFact r) (responseDecision r) (responseEntry r) (responsePosted r)]
