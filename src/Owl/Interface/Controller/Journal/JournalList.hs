-- | コントローラー：仕訳の一覧の画面の操作（既定のキーと説明は 'Owl.Interface.Catalog.Keys'）。
module Owl.Interface.Controller.Journal.JournalList
    ( JournalKey (..)
    )
where


data JournalKey
    = JournalPrevious
    | JournalNext
    | NewTransaction
    | ReverseSelected
    | OpenMasterFromJournal
    | OpenSettings
    | Quit
    deriving stock (Bounded, Enum, Eq, Ord, Show)
