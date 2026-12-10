-- | プレゼンター：帳簿の作成（UC-001）の応答。
module Interface.Presenter.Book.CreateBook
    ( presentCreatedBook
    )
where

import Application.Port.Book.CreateBook (CreateBookResponse (..))
import Interface.Catalog.Book.CreateBook (createdBookText)
import Interface.Catalog.Language (Language)
import Interface.Presenter.Notice (Notice (..), Tone (..))


presentCreatedBook :: Language -> CreateBookResponse -> Notice
presentCreatedBook lang (CreateBookResponse book) = Notice Succeeded [createdBookText lang book]
