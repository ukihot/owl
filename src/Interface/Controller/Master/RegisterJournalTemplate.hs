-- | コントローラー：仕訳辞書の追加（FR-MST-005）。入力欄を 'RegisterJournalTemplateRequest' に詰め替える。
module Interface.Controller.Master.RegisterJournalTemplate
    ( RegisterJournalTemplateField (..)
    , registerJournalTemplateFields
    , registerJournalTemplateRequest
    , registerJournalTemplateUseCase
    )
where

import Data.Text (Text)

import Application.Command.Master.RegisterJournalTemplate (registerJournalTemplate)
import Application.Port.Master.RegisterJournalTemplate
import Application.Port.Resolve.Input (JournalTemplateRequest (..))
import Domain.Shared.Validation (toEither)
import Interface.Controller.Form
import Interface.Controller.Master.JournalTemplateForm (parseSearchTerms, parseTemplateLines)


data RegisterJournalTemplateField
    = RegisterJournalTemplateName
    | RegisterJournalTemplateSearchTerms
    | RegisterJournalTemplateDescription
    | RegisterJournalTemplateLines
    deriving stock (Bounded, Enum, Eq, Ord, Show)


registerJournalTemplateFields :: [(RegisterJournalTemplateField, Text)]
registerJournalTemplateFields =
    [ (RegisterJournalTemplateName, mempty)
    , (RegisterJournalTemplateSearchTerms, mempty)
    , (RegisterJournalTemplateDescription, mempty)
    , (RegisterJournalTemplateLines, mempty)
    ]


registerJournalTemplateRequest
    :: Form RegisterJournalTemplateField
    -> Either [FieldError RegisterJournalTemplateField] RegisterJournalTemplateRequest
registerJournalTemplateRequest form =
    toEither
        ( RegisterJournalTemplateRequest
            <$> ( JournalTemplateRequest
                    <$> text form RegisterJournalTemplateName
                    <*> (parseSearchTerms <$> text form RegisterJournalTemplateSearchTerms)
                    <*> text form RegisterJournalTemplateDescription
                    <*> required
                        form
                        RegisterJournalTemplateLines
                        parseTemplateLines
                        NotTemplateLines
                )
        )


registerJournalTemplateUseCase
    :: Form RegisterJournalTemplateField
    -> Either [FieldError RegisterJournalTemplateField] (UseCase RegisterJournalTemplateResponse)
registerJournalTemplateUseCase form =
    (\r env s -> registerJournalTemplate env s r) <$> registerJournalTemplateRequest form
