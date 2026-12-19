{- | コントローラー：仕訳辞書の展開（FR-MST-005、MS8）。

入力欄を 'ApplyJournalTemplateRequest' に詰め替える。作るのは編集可能な下書きだけで、
確定はしない。
-}
module Interface.Controller.Master.ApplyJournalTemplate
    ( ApplyJournalTemplateField (..)
    , applyJournalTemplateFields
    , applyJournalTemplateRequest
    , applyJournalTemplateUseCase
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Application.Command.Master.ApplyJournalTemplate (applyJournalTemplate)
import Application.Port.Master.ApplyJournalTemplate
import Domain.Shared.Validation (toEither)
import Interface.Controller.Form
import Interface.Controller.Master.JournalTemplateForm (parseTemplateAmounts)


data ApplyJournalTemplateField
    = ApplyJournalTemplateTemplate
    | ApplyJournalTemplateDate
    | ApplyJournalTemplateDescription
    | ApplyJournalTemplateAmounts
    | ApplyJournalTemplateReason
    deriving stock (Bounded, Enum, Eq, Ord, Show)


-- | 入力欄と初期値（選んだ辞書・今日・辞書の摘要）。
applyJournalTemplateFields
    :: Text -> Day -> Text -> [(ApplyJournalTemplateField, Text)]
applyJournalTemplateFields template today description =
    [ (ApplyJournalTemplateTemplate, template)
    , (ApplyJournalTemplateDate, showDay today)
    , (ApplyJournalTemplateDescription, description)
    , (ApplyJournalTemplateAmounts, mempty)
    , (ApplyJournalTemplateReason, mempty)
    ]


applyJournalTemplateRequest
    :: Form ApplyJournalTemplateField
    -> Either [FieldError ApplyJournalTemplateField] ApplyJournalTemplateRequest
applyJournalTemplateRequest form =
    toEither
        ( ApplyJournalTemplateRequest
            <$> text form ApplyJournalTemplateTemplate
            <*> date form ApplyJournalTemplateDate
            <*> optional form ApplyJournalTemplateDescription
            <*> parsed form ApplyJournalTemplateAmounts parseTemplateAmounts NotTemplateAmounts
            <*> text form ApplyJournalTemplateReason
        )


applyJournalTemplateUseCase
    :: Form ApplyJournalTemplateField
    -> Either [FieldError ApplyJournalTemplateField] (UseCase ApplyJournalTemplateResponse)
applyJournalTemplateUseCase form =
    (\r env s -> applyJournalTemplate env s r) <$> applyJournalTemplateRequest form
