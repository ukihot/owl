-- | View の共通部分：Brick の部品の名前（カーソル・スクロールの対象）。
module Interface.View.Name
    ( Name (..)
    )
where


data Name
    = FieldName Int
    | JournalList
    | MasterList
    | LookupList
    | ExploreField
    | HelpList
    deriving stock (Eq, Ord, Show)
