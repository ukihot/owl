-- | プレゼンター：帳簿の作成（UC-001）の応答。
module Owl.Interface.Presenter.Book.CreateBook
    ( presentCreatedBook
    )
where

import Owl.Application.Port.Book.CreateBook (CreateBookResponse (..))
import Owl.Interface.Presenter.Notice (Notice (..), Tone (..))


presentCreatedBook :: CreateBookResponse -> Notice
presentCreatedBook (CreateBookResponse book) = Notice Succeeded ["Created book " <> book <> "."]
