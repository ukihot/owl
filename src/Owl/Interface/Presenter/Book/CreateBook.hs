-- | プレゼンター：帳簿の作成（UC-001）の応答。
module Owl.Interface.Presenter.Book.CreateBook
    ( presentCreatedBook
    )
where

import Owl.Application.Port.Book.CreateBook (CreateBookResponse (..))
import Owl.Interface.Catalog.Book.CreateBook (createdBookText)
import Owl.Interface.Catalog.Language (Language)
import Owl.Interface.Presenter.Notice (Notice (..), Tone (..))


presentCreatedBook :: Language -> CreateBookResponse -> Notice
presentCreatedBook lang (CreateBookResponse book) = Notice Succeeded [createdBookText lang book]
