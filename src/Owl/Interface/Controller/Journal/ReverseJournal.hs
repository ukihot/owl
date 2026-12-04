-- | コントローラー：仕訳の取消（FR-COR-001）。入力欄を 'ReverseJournalRequest' に詰め替える。
module Owl.Interface.Controller.Journal.ReverseJournal
    ( reversalFields
    , reversalRequest
    , reversalUseCase
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Owl.Application.Command.Journal.ReverseJournal (reverseJournal)
import Owl.Application.Port.Journal.ReverseJournal
import Owl.Domain.Shared.Validation (toEither)
import Owl.Interface.Controller.Form


-- | 入力欄と初期値。対象の仕訳は一覧で選んだもの。消込は明示しない限り取り消さない（J10）。
reversalFields :: Text -> Day -> [(Text, Text)]
reversalFields entry today =
    [ ("Entry", entry)
    , ("Date", showDay today)
    , ("Reason", "")
    , ("Cancel clearings", "no")
    ]


reversalRequest :: Form -> Either [FieldError] ReverseJournalRequest
reversalRequest form =
    toEither
        ( ReverseJournalRequest
            <$> text form "Entry"
            <*> date form "Date"
            <*> text form "Reason"
            <*> choice form "Cancel clearings" yesNo
        )


reversalUseCase :: Form -> Either [FieldError] (UseCase ReverseJournalResponse)
reversalUseCase form = (\r env s -> reverseJournal env s r) <$> reversalRequest form
