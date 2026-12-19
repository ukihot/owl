-- | コントローラー：仕訳辞書の変更（FR-MST-005）。入力欄を 'ChangeJournalTemplateRequest' に詰め替える。
module Interface.Controller.Master.ChangeJournalTemplate
    ( ChangeJournalTemplateField (..)
    , changeJournalTemplateFields
    , changeJournalTemplateRequest
    , changeJournalTemplateUseCase
    )
where

import Data.Text (Text)

import Application.Command.Master.ChangeJournalTemplate (changeJournalTemplate)
import Application.Port.Master.ChangeJournalTemplate
import Application.Port.Resolve.Input (JournalTemplateRequest (..))
import Domain.Shared.Validation (toEither)
import Interface.Controller.Form
import Interface.Controller.Master.JournalTemplateForm (parseSearchTerms, parseTemplateLines)


data ChangeJournalTemplateField
    = ChangeJournalTemplateTemplate
    | ChangeJournalTemplateName
    | ChangeJournalTemplateSearchTerms
    | ChangeJournalTemplateDescription
    | ChangeJournalTemplateLines
    | ChangeJournalTemplateReason
    deriving stock (Bounded, Enum, Eq, Ord, Show)


-- | 入力欄と初期値（マスタ画面で選んだ項目の今の値。検索語と明細は欄の形に直して渡す）。
changeJournalTemplateFields
    :: Text -> Text -> Text -> Text -> Text -> [(ChangeJournalTemplateField, Text)]
changeJournalTemplateFields template name searchTerms description lines' =
    [ (ChangeJournalTemplateTemplate, template)
    , (ChangeJournalTemplateName, name)
    , (ChangeJournalTemplateSearchTerms, searchTerms)
    , (ChangeJournalTemplateDescription, description)
    , (ChangeJournalTemplateLines, lines')
    , (ChangeJournalTemplateReason, mempty)
    ]


changeJournalTemplateRequest
    :: Form ChangeJournalTemplateField
    -> Either [FieldError ChangeJournalTemplateField] ChangeJournalTemplateRequest
changeJournalTemplateRequest form =
    toEither
        ( ChangeJournalTemplateRequest
            <$> text form ChangeJournalTemplateTemplate
            <*> ( JournalTemplateRequest
                    <$> text form ChangeJournalTemplateName
                    <*> (parseSearchTerms <$> text form ChangeJournalTemplateSearchTerms)
                    <*> text form ChangeJournalTemplateDescription
                    <*> required form ChangeJournalTemplateLines parseTemplateLines NotTemplateLines
                )
            <*> text form ChangeJournalTemplateReason
        )


changeJournalTemplateUseCase
    :: Form ChangeJournalTemplateField
    -> Either [FieldError ChangeJournalTemplateField] (UseCase ChangeJournalTemplateResponse)
changeJournalTemplateUseCase form =
    (\r env s -> changeJournalTemplate env s r) <$> changeJournalTemplateRequest form
