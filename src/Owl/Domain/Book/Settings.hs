-- | 帳簿の識別と設定（設計書 6.1.1）。
module Owl.Domain.Book.Settings
    ( BookId
    , EntityKind (..)
    , Entity (..)
    , BookInput (..)
    , Book
    , bookId
    , bookContents
    , BookSetting (..)
    , BookSettingError (..)
    , BookEvent (..)
    , settingChange
    , createBook
    , changeSetting
    , applyEvent
    )
where

import Data.Data (Data)
import Data.Text (Text)
import GHC.Generics (Generic)

import Data.Text qualified as T

import Owl.Domain.Shared.Id
import Owl.Domain.Shared.Money (Currency)
import Owl.Domain.Shared.Reason (Reason)
import Owl.Domain.Shared.Validation


type BookId = Id 'KBook


data EntityKind = SoleProprietor | Corporation | Individual deriving stock (Data, Eq, Generic, Show)


data Entity = Entity Text EntityKind deriving stock (Data, Eq, Generic, Show)


data BookInput = BookInput
    { bookName :: Text
    , accountingEntity :: Entity
    , functionalCurrency :: Currency
    , displayTimeZone :: Text
    }
    deriving stock (Data, Eq, Generic, Show)


data Book = Book BookId BookInput deriving stock (Data, Eq, Generic, Show)


bookId :: Book -> BookId
bookId (Book i _) = i


bookContents :: Book -> BookInput
bookContents (Book _ input) = input


data BookSetting = RenameBook Text | ChangeEntity Entity | ChangeCurrency Currency | ChangeTimeZone Text
    deriving stock (Data, Eq, Generic, Show)


data BookSettingError
    = EmptyBookName
    | EmptyEntityName
    | EmptyTimeZone
    | CurrencyLocked
    | BookSettingUnchanged
    deriving stock (Data, Eq, Generic, Show)


data BookEvent = BookCreated Book | BookSettingChanged BookSetting BookSetting Reason
    deriving stock (Data, Eq, Generic, Show)


settingChange :: BookEvent -> Maybe (BookSetting, BookSetting, Reason)
settingChange (BookSettingChanged old new reason) = Just (old, new, reason)
settingChange (BookCreated _) = Nothing


createBook :: BookId -> BookInput -> Either [BookSettingError] BookEvent
createBook i input =
    toEither (BookCreated (Book i input) <$ validate input)


changeSetting :: Bool -> BookSetting -> Reason -> Book -> Either [BookSettingError] BookEvent
changeSetting posted setting reason (Book _ input) =
    toEither $
        BookSettingChanged previous setting reason
            <$ ( validate (withSetting setting input)
                    *> check (not currencyChange || not posted) CurrencyLocked
                    *> check (previous /= setting) BookSettingUnchanged
               )
    where
        previous = case setting of
            RenameBook _ -> RenameBook (bookName input)
            ChangeEntity _ -> ChangeEntity (accountingEntity input)
            ChangeCurrency _ -> ChangeCurrency (functionalCurrency input)
            ChangeTimeZone _ -> ChangeTimeZone (displayTimeZone input)
        currencyChange = case setting of ChangeCurrency _ -> previous /= setting; _ -> False


applyEvent :: Maybe Book -> BookEvent -> Maybe Book
applyEvent state = \case
    BookCreated book -> Just book
    BookSettingChanged _ new _ -> fmap (\(Book i input) -> Book i (withSetting new input)) state


withSetting :: BookSetting -> BookInput -> BookInput
withSetting setting input = case setting of
    RenameBook name -> input {bookName = name}
    ChangeEntity entity -> input {accountingEntity = entity}
    ChangeCurrency currency -> input {functionalCurrency = currency}
    ChangeTimeZone zone -> input {displayTimeZone = zone}


validate :: BookInput -> Validation [BookSettingError] ()
validate input =
    check (nonempty (bookName input)) EmptyBookName
        *> check (nonempty name) EmptyEntityName
        *> check (nonempty (displayTimeZone input)) EmptyTimeZone
    where
        Entity name _ = accountingEntity input
        nonempty = not . T.null . T.strip
