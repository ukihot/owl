{-# LANGUAGE TemplateHaskell #-}

{- | 文言：仕訳の一覧の画面。
文言の正本は @messages/journal/journal-list/@ の JSON 定義。
-}
module Interface.Catalog.Journal.JournalList
    ( JournalText (..)
    , journalText
    , appTitle
    , bookTitle
    , groupDigits
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Data.Text qualified as T

import Domain.Ledger.Journal (EntryStatus (..))
import Interface.Catalog.Language (Language, localeOf)
import Interface.Catalog.Token (digitSeparator)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/journal/journal-list"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


data JournalText
    = JournalLabel
    | NoEntriesYet
    | StatusText EntryStatus
    | ReversedBy Text
    | Reverses Text
    | Corrects Text
    | Adjusts Text
    deriving stock (Eq, Show)


journalText :: Language -> JournalText -> Text
journalText lang = \case
    JournalLabel -> label locale
    NoEntriesYet -> noEntriesYet locale
    StatusText Posted -> statusPosted locale
    StatusText Draft -> statusDraft locale
    ReversedBy e -> reversedBy locale e
    Reverses e -> reverses locale e
    Corrects e -> corrects locale e
    Adjusts e -> adjusts locale e
    where
        locale = localeOf lang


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
        T.reverse (T.intercalate (T.singleton digitSeparator) (T.chunksOf 3 (T.reverse (T.show n))))
