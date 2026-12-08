-- | 文言：帳簿の作成（UC-001）。
module Owl.Interface.Catalog.Book.CreateBook
    ( createBookTitle
    , bookFieldLabel
    , createdBookText
    )
where

import Data.Text (Text)

import Owl.Interface.Catalog.Language (Language (..))
import Owl.Interface.Controller.Book.CreateBook (BookField (..))


createBookTitle :: Language -> Text
createBookTitle = \case
    English -> "Create a book"
    Japanese -> "帳簿の作成"


bookFieldLabel :: Language -> BookField -> Text
bookFieldLabel = \case
    English -> \case
        BookNameField -> "Book name"
        EntityNameField -> "Entity name"
        EntityKindField -> "Entity kind"
        CurrencyField -> "Currency"
        TimeZoneField -> "Time zone"
        YearStartField -> "Year start"
        YearEndField -> "Year end"
        OfficeNameField -> "Office name"
        OfficePostalCodeField -> "Office postal code (optional)"
        OfficeAddressField -> "Office address"
        OfficeOpenedOnField -> "Office opened on"
    Japanese -> \case
        BookNameField -> "帳簿の名前"
        EntityNameField -> "事業者の名前"
        EntityKindField -> "事業者の種類"
        CurrencyField -> "通貨"
        TimeZoneField -> "時間帯"
        YearStartField -> "会計年度の開始日"
        YearEndField -> "会計年度の終了日"
        OfficeNameField -> "事業所の名前"
        OfficePostalCodeField -> "事業所の郵便番号（任意）"
        OfficeAddressField -> "事業所の所在地"
        OfficeOpenedOnField -> "事業所の開設日"


-- | 作成した帳簿の短縮 ID を添える。
createdBookText :: Language -> Text -> Text
createdBookText = \case
    English -> \book -> "Created book " <> book <> "."
    Japanese -> \book -> "帳簿 " <> book <> " を作成しました。"
