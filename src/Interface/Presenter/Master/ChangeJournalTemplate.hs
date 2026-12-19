-- | プレゼンター：仕訳辞書（FR-MST-005）の応答。
module Interface.Presenter.Master.ChangeJournalTemplate
    ( presentChangeJournalTemplate
    )
where

import Application.Port.Master.ChangeJournalTemplate (ChangeJournalTemplateResponse (..))
import Interface.Catalog.Language (Language)
import Interface.Catalog.Master.ChangeJournalTemplate (changeJournalTemplateDoneText)
import Interface.Presenter.Notice (Notice (..), Tone (..))


presentChangeJournalTemplate :: Language -> ChangeJournalTemplateResponse -> Notice
presentChangeJournalTemplate lang response = Notice Succeeded [changeJournalTemplateDoneText lang (value response)]
    where
        value = \case
            ChangeJournalTemplateResponse x -> x
