-- | プレゼンター：仕訳の取消（FR-COR-001）の応答。一緒に取り消した消込も示す（J10）。
module Interface.Presenter.Journal.ReverseJournal
    ( presentReversed
    )
where

import Application.Port.Journal.ReverseJournal (ReverseJournalResponse (..))
import Interface.Catalog.Journal.ReverseJournal (cancelledClearingText, reversedText)
import Interface.Catalog.Language (Language)
import Interface.Presenter.Notice (Notice (..), Tone (..))


presentReversed :: Language -> ReverseJournalResponse -> Notice
presentReversed lang (ReverseJournalResponse reversal cancelled) =
    Notice Succeeded (reversedText lang reversal : map (cancelledClearingText lang) cancelled)
