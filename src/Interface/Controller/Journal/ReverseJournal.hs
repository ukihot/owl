-- | コントローラー：仕訳の取消（FR-COR-001）。入力欄を 'ReverseJournalRequest' に詰め替える。
module Interface.Controller.Journal.ReverseJournal
    ( ReversalField (..)
    , reversalFields
    , reversalRequest
    , reversalUseCase
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Application.Command.Journal.ReverseJournal (reverseJournal)
import Application.Port.Journal.ReverseJournal
import Domain.Shared.Validation (toEither)
import Interface.Catalog.Token (defaultCancelClearings, tokenOf)
import Interface.Controller.Form


data ReversalField
    = EntryField
    | ReversalDateField
    | ReversalReasonField
    | CancelClearingsField
    deriving stock (Bounded, Enum, Eq, Ord, Show)


-- | 入力欄と初期値。対象の仕訳は一覧で選んだもの。消込は明示しない限り取り消さない（J10）。
reversalFields :: Text -> Day -> [(ReversalField, Text)]
reversalFields entry today =
    [ (EntryField, entry)
    , (ReversalDateField, showDay today)
    , (ReversalReasonField, mempty)
    , (CancelClearingsField, tokenOf yesNo defaultCancelClearings)
    ]


reversalRequest :: Form ReversalField -> Either [FieldError ReversalField] ReverseJournalRequest
reversalRequest form =
    toEither
        ( ReverseJournalRequest
            <$> text form EntryField
            <*> date form ReversalDateField
            <*> text form ReversalReasonField
            <*> choice form CancelClearingsField yesNo
        )


reversalUseCase
    :: Form ReversalField -> Either [FieldError ReversalField] (UseCase ReverseJournalResponse)
reversalUseCase form = (\r env s -> reverseJournal env s r) <$> reversalRequest form
