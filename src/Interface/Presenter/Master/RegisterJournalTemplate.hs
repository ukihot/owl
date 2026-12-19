-- | プレゼンター：仕訳辞書（FR-MST-005）の応答。
module Interface.Presenter.Master.RegisterJournalTemplate
    ( presentRegisterJournalTemplate
    )
where

import Application.Port.Master.RegisterJournalTemplate (RegisterJournalTemplateResponse (..))
import Interface.Catalog.Language (Language)
import Interface.Catalog.Master.RegisterJournalTemplate (registerJournalTemplateDoneText)
import Interface.Presenter.Notice (Notice (..), Tone (..))


presentRegisterJournalTemplate :: Language -> RegisterJournalTemplateResponse -> Notice
presentRegisterJournalTemplate lang response = Notice Succeeded [registerJournalTemplateDoneText lang (value response)]
    where
        value = \case
            RegisterJournalTemplateResponse x -> x
