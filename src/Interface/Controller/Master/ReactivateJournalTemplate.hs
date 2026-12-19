-- | コントローラー：仕訳辞書の再開（FR-MST-005）。入力欄を 'ReactivateJournalTemplateRequest' に詰め替える。
module Interface.Controller.Master.ReactivateJournalTemplate
    ( ReactivateJournalTemplateField (..)
    , reactivateJournalTemplateFields
    , reactivateJournalTemplateRequest
    , reactivateJournalTemplateUseCase
    )
where

import Data.Text (Text)

import Application.Command.Master.ReactivateJournalTemplate (reactivateJournalTemplate)
import Application.Port.Master.ReactivateJournalTemplate
import Domain.Shared.Validation (toEither)
import Interface.Controller.Form


data ReactivateJournalTemplateField
    = ReactivateJournalTemplateTemplate
    | ReactivateJournalTemplateReason
    deriving stock (Bounded, Enum, Eq, Ord, Show)


reactivateJournalTemplateFields :: Text -> [(ReactivateJournalTemplateField, Text)]
reactivateJournalTemplateFields template =
    [ (ReactivateJournalTemplateTemplate, template)
    , (ReactivateJournalTemplateReason, mempty)
    ]


reactivateJournalTemplateRequest
    :: Form ReactivateJournalTemplateField
    -> Either [FieldError ReactivateJournalTemplateField] ReactivateJournalTemplateRequest
reactivateJournalTemplateRequest form =
    toEither
        ( ReactivateJournalTemplateRequest
            <$> text form ReactivateJournalTemplateTemplate
            <*> text form ReactivateJournalTemplateReason
        )


reactivateJournalTemplateUseCase
    :: Form ReactivateJournalTemplateField
    -> Either [FieldError ReactivateJournalTemplateField] (UseCase ReactivateJournalTemplateResponse)
reactivateJournalTemplateUseCase form = (\r env s -> reactivateJournalTemplate env s r) <$> reactivateJournalTemplateRequest form
