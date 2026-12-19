-- | プレゼンター：仕訳辞書（FR-MST-005）の応答。
module Interface.Presenter.Master.ApplyJournalTemplate
    ( presentApplyJournalTemplate
    )
where

import Application.Port.Master.ApplyJournalTemplate (ApplyJournalTemplateResponse (..))
import Interface.Catalog.Language (Language)
import Interface.Catalog.Master.ApplyJournalTemplate (applyJournalTemplateDoneText)
import Interface.Presenter.Notice (Notice (..), Tone (..))


presentApplyJournalTemplate :: Language -> ApplyJournalTemplateResponse -> Notice
presentApplyJournalTemplate lang response = Notice Succeeded [applyJournalTemplateDoneText lang (value response)]
    where
        value = \case
            ApplyJournalTemplateResponse x -> x
