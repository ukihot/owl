{-# LANGUAGE TemplateHaskell #-}

{- | 文言：画面の遷移を待つ間に右下へ出す処理中の表示（設計書 11.7.1）。
文言の正本は @messages/activity/@ の JSON 定義。
-}
module Interface.Catalog.Activity
    ( Activity (..)
    , activityText
    , elapsedText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/activity"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


-- | 待っている処理。
data Activity
    = CreatingBook
    | RecordingTransaction
    | ReversingJournal
    | SavingSettings
    | SavingMaster
    deriving stock (Bounded, Enum, Eq, Show)


activityText :: Language -> Activity -> Text
activityText lang = \case
    CreatingBook -> activityCreatingBook (localeOf lang)
    RecordingTransaction -> activityRecordingTransaction (localeOf lang)
    ReversingJournal -> activityReversingJournal (localeOf lang)
    SavingSettings -> activitySavingSettings (localeOf lang)
    SavingMaster -> activitySavingMaster (localeOf lang)


-- | 待った秒数（1 秒以上のときだけ添える）。
elapsedText :: Language -> Int -> Text
elapsedText lang = elapsed (localeOf lang)
