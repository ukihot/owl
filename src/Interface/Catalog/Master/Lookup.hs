{-# LANGUAGE TemplateHaskell #-}

{- | 文言：入力欄の候補とマスタの参照（FR-MST-007）。
文言の正本は @messages/master/lookup/@ の JSON 定義。
-}
module Interface.Catalog.Master.Lookup
    ( lookupTitle
    , noMatchText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)
import Interface.Controller.Master.Lookup (Lookup (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/master/lookup"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


lookupTitle :: Language -> Lookup -> Text
lookupTitle lang = \case
    PostableAccounts -> titlePostableAccounts (localeOf lang)
    SummaryAccounts -> titleSummaryAccounts (localeOf lang)
    Counterparties -> titleCounterparties (localeOf lang)
    Offices -> titleOffices (localeOf lang)


noMatchText :: Language -> Text
noMatchText lang = noMatch (localeOf lang)
