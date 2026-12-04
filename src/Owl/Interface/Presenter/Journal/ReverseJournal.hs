-- | プレゼンター：仕訳の取消（FR-COR-001）の応答。一緒に取り消した消込も示す（J10）。
module Owl.Interface.Presenter.Journal.ReverseJournal
    ( presentReversed
    )
where

import Owl.Application.Port.Journal.ReverseJournal (ReverseJournalResponse (..))
import Owl.Interface.Catalog.Journal.ReverseJournal (cancelledClearingText, reversedText)
import Owl.Interface.Catalog.Language (Language)
import Owl.Interface.Presenter.Notice (Notice (..), Tone (..))


presentReversed :: Language -> ReverseJournalResponse -> Notice
presentReversed lang (ReverseJournalResponse reversal cancelled) =
    Notice Succeeded (reversedText lang reversal : map (cancelledClearingText lang) cancelled)
