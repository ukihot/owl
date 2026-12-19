-- | コントローラー：仕訳の一覧の画面の操作（既定のキーと説明は 'Interface.Catalog.Keys'）。
module Interface.Controller.Journal.JournalList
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
    | OpenExplore
    | JournalHelp
    | Quit
    deriving stock (Bounded, Enum, Eq, Ord, Show)
