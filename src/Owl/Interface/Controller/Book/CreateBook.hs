-- | コントローラー：帳簿の作成（UC-001）。入力欄を 'CreateBookRequest' に詰め替える。
module Owl.Interface.Controller.Book.CreateBook
    ( bookFields
    , bookRequest
    , bookUseCase
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day, fromGregorian, toGregorian)

import Owl.Application.Command.Book.CreateBook (createBook)
import Owl.Application.Port.Book.CreateBook
import Owl.Domain.Book.Settings (EntityKind (..))
import Owl.Domain.Shared.Validation (toEither)
import Owl.Interface.Controller.Form


-- | 入力欄と初期値。会計年度の初期値は今日を含む暦年。
bookFields :: Day -> [(Text, Text)]
bookFields today =
    [ ("Book name", "")
    , ("Entity name", "")
    , ("Entity kind", "sole-proprietor")
    , ("Currency", "JPY")
    , ("Time zone", "Asia/Tokyo")
    , ("Year start", showDay (fromGregorian year 1 1))
    , ("Year end", showDay (fromGregorian year 12 31))
    ]
    where
        (year, _, _) = toGregorian today


bookRequest :: Form -> Either [FieldError] CreateBookRequest
bookRequest form =
    toEither
        ( CreateBookRequest
            <$> text form "Book name"
            <*> text form "Entity name"
            <*> choice form "Entity kind" entityKindNames
            <*> text form "Currency"
            <*> text form "Time zone"
            <*> date form "Year start"
            <*> date form "Year end"
        )


bookUseCase :: Form -> Either [FieldError] (UseCase CreateBookResponse)
bookUseCase form = (\r env s -> createBook env s r) <$> bookRequest form


entityKindNames :: [(Text, EntityKind)]
entityKindNames = [("sole-proprietor", SoleProprietor), ("corporation", Corporation), ("individual", Individual)]
