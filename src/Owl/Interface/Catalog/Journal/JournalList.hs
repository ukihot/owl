-- | 文言：仕訳の一覧の画面。
module Owl.Interface.Catalog.Journal.JournalList
    ( JournalText (..)
    , journalText
    , appTitle
    , bookTitle
    , groupDigits
    )
where

import Data.Text (Text)

import Data.Text qualified as T

import Owl.Domain.Ledger.Journal (EntryStatus (..))
import Owl.Interface.Catalog.Language (Language (..))
import Owl.Interface.Catalog.Token (digitSeparator)


data JournalText
    = JournalLabel
    | NoEntriesYet
    | JournalHelp
    | StatusText EntryStatus
    | ReversedBy Text
    | Reverses Text
    | Corrects Text
    | Adjusts Text
    deriving stock (Eq, Show)


journalText :: Language -> JournalText -> Text
journalText = \case
    English -> \case
        JournalLabel -> " Journal "
        NoEntriesYet -> "No journal entries yet. Press n to record a transaction."
        JournalHelp -> "↑/↓ select   n new transaction   r reverse selected   s settings   q quit"
        StatusText Posted -> "posted"
        StatusText Draft -> "draft"
        ReversedBy e -> "reversed by " <> e
        Reverses e -> "reverses " <> e
        Corrects e -> "corrects " <> e
        Adjusts e -> "adjusts " <> e
    Japanese -> \case
        JournalLabel -> " 仕訳帳 "
        NoEntriesYet -> "仕訳はまだありません。n で取引を記録します。"
        JournalHelp -> "↑/↓ 選択   n 取引の記録   r 選んだ仕訳の取消   s 設定   q 終了"
        StatusText Posted -> "確定"
        StatusText Draft -> "下書き"
        ReversedBy e -> e <> " で取消"
        Reverses e -> e <> " の取消"
        Corrects e -> e <> " の訂正"
        Adjusts e -> e <> " の差額修正"


appTitle :: Text
appTitle = "owl"


-- | 帳簿を開いているときの題。
bookTitle :: Text -> Text
bookTitle name = appTitle <> " · " <> name


-- | 3 桁ごとに区切る。
groupDigits :: Integer -> Text
groupDigits n
    | n < 0 = T.cons '-' (groupDigits (negate n))
    | otherwise =
        T.reverse (T.intercalate (T.singleton digitSeparator) (T.chunksOf 3 (T.reverse (T.pack (show n)))))
