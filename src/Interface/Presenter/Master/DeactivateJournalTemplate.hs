-- | プレゼンター：仕訳辞書（FR-MST-005）の応答。
module Interface.Presenter.Master.DeactivateJournalTemplate
    ( presentDeactivateJournalTemplate
    )
where

import Application.Port.Master.DeactivateJournalTemplate (DeactivateJournalTemplateResponse (..))
import Interface.Catalog.Language (Language)
import Interface.Catalog.Master.DeactivateJournalTemplate (deactivateJournalTemplateDoneText)
import Interface.Presenter.Notice (Notice (..), Tone (..))


presentDeactivateJournalTemplate :: Language -> DeactivateJournalTemplateResponse -> Notice
presentDeactivateJournalTemplate lang response = Notice Succeeded [deactivateJournalTemplateDoneText lang (value response)]
    where
        value = \case
            DeactivateJournalTemplateResponse x -> x
