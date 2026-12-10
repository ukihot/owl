-- | プレゼンター：単純な取引の一括記録（要件 7.1）の応答。何が別々の記録として作られたかを示す（UX-006）。
module Interface.Presenter.Transaction.RecordTransaction
    ( presentRecorded
    )
where

import Application.Port.Transaction.RecordTransaction (RecordTransactionResponse (..))
import Interface.Catalog.Language (Language)
import Interface.Catalog.Transaction.RecordTransaction (recordedText)
import Interface.Presenter.Notice (Notice (..), Tone (..))


presentRecorded :: Language -> RecordTransactionResponse -> Notice
presentRecorded lang r =
    Notice
        Succeeded
        [recordedText lang (responseFact r) (responseDecision r) (responseEntry r) (responsePosted r)]
