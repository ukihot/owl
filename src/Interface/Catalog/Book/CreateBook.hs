{-# LANGUAGE TemplateHaskell #-}

-- | 文言：帳簿の作成（UC-001）。文言の正本は @messages/book/create-book/@ の JSON 定義。
module Interface.Catalog.Book.CreateBook
    ( createBookTitle
    , bookFieldLabel
    , createdBookText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)
import Interface.Controller.Book.CreateBook (BookField (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/book/create-book"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


createBookTitle :: Language -> Text
createBookTitle lang = title (localeOf lang)


bookFieldLabel :: Language -> BookField -> Text
bookFieldLabel lang = \case
    BookNameField -> fieldBookName loc
    EntityNameField -> fieldEntityName loc
    EntityKindField -> fieldEntityKind loc
    CurrencyField -> fieldCurrency loc
    TimeZoneField -> fieldTimeZone loc
    YearStartField -> fieldYearStart loc
    YearEndField -> fieldYearEnd loc
    OfficeNameField -> fieldOfficeName loc
    OfficePostalCodeField -> fieldOfficePostalCode loc
    OfficeAddressField -> fieldOfficeAddress loc
    OfficeOpenedOnField -> fieldOfficeOpenedOn loc
    where
        loc = localeOf lang


-- | 作成した帳簿の短縮 ID を添える。
createdBookText :: Language -> Text -> Text
createdBookText lang = createdBook (localeOf lang)
