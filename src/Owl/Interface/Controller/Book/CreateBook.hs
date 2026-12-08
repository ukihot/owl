-- | コントローラー：帳簿の作成（UC-001）。入力欄を 'CreateBookRequest' に詰め替える。
module Owl.Interface.Controller.Book.CreateBook
    ( BookField (..)
    , bookFields
    , bookRequest
    , bookUseCase
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day, fromGregorian, toGregorian)

import Owl.Application.Command.Book.CreateBook (createBook)
import Owl.Application.Port.Book.CreateBook
import Owl.Application.Port.Resolve.Input (OfficeRequest (..))
import Owl.Domain.Shared.Validation (toEither)
import Owl.Interface.Catalog.Token
    ( defaultCurrency
    , defaultEntityKind
    , defaultTimeZone
    , entityKindTokens
    , tokenOf
    )
import Owl.Interface.Controller.Form


data BookField
    = BookNameField
    | EntityNameField
    | EntityKindField
    | CurrencyField
    | TimeZoneField
    | YearStartField
    | YearEndField
    | OfficeNameField
    | OfficePostalCodeField
    | OfficeAddressField
    | OfficeOpenedOnField
    deriving stock (Bounded, Enum, Eq, Ord, Show)


-- | 入力欄と初期値。会計年度の初期値は今日を含む暦年、初回事業所の開設日の初期値はその開始日。
bookFields :: Day -> [(BookField, Text)]
bookFields today =
    [ (BookNameField, mempty)
    , (EntityNameField, mempty)
    , (EntityKindField, tokenOf entityKindTokens defaultEntityKind)
    , (CurrencyField, defaultCurrency)
    , (TimeZoneField, defaultTimeZone)
    , (YearStartField, showDay (fromGregorian year 1 1))
    , (YearEndField, showDay (fromGregorian year 12 31))
    , (OfficeNameField, mempty)
    , (OfficePostalCodeField, mempty)
    , (OfficeAddressField, mempty)
    , (OfficeOpenedOnField, showDay (fromGregorian year 1 1))
    ]
    where
        (year, _, _) = toGregorian today


bookRequest :: Form BookField -> Either [FieldError BookField] CreateBookRequest
bookRequest form =
    toEither
        ( CreateBookRequest
            <$> text form BookNameField
            <*> text form EntityNameField
            <*> choice form EntityKindField entityKindTokens
            <*> text form CurrencyField
            <*> text form TimeZoneField
            <*> date form YearStartField
            <*> date form YearEndField
            <*> ( OfficeRequest
                    <$> text form OfficeNameField
                    <*> optional form OfficePostalCodeField
                    <*> text form OfficeAddressField
                    <*> date form OfficeOpenedOnField
                )
        )


bookUseCase :: Form BookField -> Either [FieldError BookField] (UseCase CreateBookResponse)
bookUseCase form = (\r env s -> createBook env s r) <$> bookRequest form
