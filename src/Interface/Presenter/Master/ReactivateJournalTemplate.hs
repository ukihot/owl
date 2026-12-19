-- | プレゼンター：仕訳辞書（FR-MST-005）の応答。
module Interface.Presenter.Master.ReactivateJournalTemplate
    ( presentReactivateJournalTemplate
    )
where

import Application.Port.Master.ReactivateJournalTemplate (ReactivateJournalTemplateResponse (..))
import Interface.Catalog.Language (Language)
import Interface.Catalog.Master.ReactivateJournalTemplate (reactivateJournalTemplateDoneText)
import Interface.Presenter.Notice (Notice (..), Tone (..))


presentReactivateJournalTemplate :: Language -> ReactivateJournalTemplateResponse -> Notice
presentReactivateJournalTemplate lang response = Notice Succeeded [reactivateJournalTemplateDoneText lang (value response)]
    where
        value = \case
            ReactivateJournalTemplateResponse x -> x
