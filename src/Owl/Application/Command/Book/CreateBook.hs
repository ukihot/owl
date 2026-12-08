-- | 帳簿の作成（UC-001）。帳簿・初回事業所・会計年度・標準勘定科目・既定方針を一つの Tx で作る。
module Owl.Application.Command.Book.CreateBook
    ( createBook
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Book.CreateBook
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Input (toOfficeInput)
import Owl.Application.Port.Resolve.Value (resolveCurrency)
import Owl.Domain.Book (BookCommand (..), BookState)
import Owl.Domain.Book.Settings (BookInput (..), Entity (..))
import Owl.Domain.Shared.Id (displayId)


-- | 標準勘定科目の数（付録 A）。帳簿作成時にその数だけ識別子を割り当てる。
standardAccountCount :: Int
standardAccountCount = 65


createBook
    :: CommandEnv -> BookState -> CreateBookRequest -> Either AppError (Committed CreateBookResponse)
createBook env state request = do
    currency <- requested (resolved (resolveCurrency (cbCurrency request)))
    let
        book = freshId 1 env
        accounts = [freshId (1 + i) env | i <- [1 .. standardAccountCount]]
        office = freshId (2 + standardAccountCount) env
        input =
            BookInput
                { bookName = cbName request
                , accountingEntity = Entity (cbEntityName request) (cbEntityKind request)
                , functionalCurrency = currency
                , displayTimeZone = cbTimeZone request
                }
    committed <-
        commitCommands
            env
            state
            ( CreateBook
                book
                input
                office
                (toOfficeInput (cbOffice request))
                (cbYearStart request)
                (cbYearEnd request)
                accounts
                :| []
            )
    pure (CreateBookResponse (displayId book) <$ committed)
