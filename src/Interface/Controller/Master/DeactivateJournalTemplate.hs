-- | コントローラー：仕訳辞書の使用停止（FR-MST-005）。入力欄を 'DeactivateJournalTemplateRequest' に詰め替える。
module Interface.Controller.Master.DeactivateJournalTemplate
    ( DeactivateJournalTemplateField (..)
    , deactivateJournalTemplateFields
    , deactivateJournalTemplateRequest
    , deactivateJournalTemplateUseCase
    )
where

import Data.Text (Text)

import Application.Command.Master.DeactivateJournalTemplate (deactivateJournalTemplate)
import Application.Port.Master.DeactivateJournalTemplate
import Domain.Shared.Validation (toEither)
import Interface.Controller.Form


data DeactivateJournalTemplateField
    = DeactivateJournalTemplateTemplate
    | DeactivateJournalTemplateReason
    deriving stock (Bounded, Enum, Eq, Ord, Show)


deactivateJournalTemplateFields :: Text -> [(DeactivateJournalTemplateField, Text)]
deactivateJournalTemplateFields template =
    [ (DeactivateJournalTemplateTemplate, template)
    , (DeactivateJournalTemplateReason, mempty)
    ]


deactivateJournalTemplateRequest
    :: Form DeactivateJournalTemplateField
    -> Either [FieldError DeactivateJournalTemplateField] DeactivateJournalTemplateRequest
deactivateJournalTemplateRequest form =
    toEither
        ( DeactivateJournalTemplateRequest
            <$> text form DeactivateJournalTemplateTemplate
            <*> text form DeactivateJournalTemplateReason
        )


deactivateJournalTemplateUseCase
    :: Form DeactivateJournalTemplateField
    -> Either [FieldError DeactivateJournalTemplateField] (UseCase DeactivateJournalTemplateResponse)
deactivateJournalTemplateUseCase form = (\r env s -> deactivateJournalTemplate env s r) <$> deactivateJournalTemplateRequest form
