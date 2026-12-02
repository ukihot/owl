-- | ユースケースの失敗（設計書 3.5）。どの段階で止まったかを区別する。
module Owl.Application.Command.Error
    ( AppError (..)
    , requested
    )
where

import Owl.Application.Port.Resolve.Error (RequestError, Resolving)
import Owl.Domain.Book (BookError, TransactionError)
import Owl.Domain.Shared.Validation (toEither)


data AppError
    = -- | リクエストをドメインの値に詰め替えられない（ドメインには届いていない）
      InvalidRequest [RequestError]
    | -- | ドメインが業務規則に基づいて拒否した
      Rejected [BookError]
    | -- | Tx として帳簿に適用できない
      TransactionRejected TransactionError
    | -- | 判断の結果、記録すべき変化がない（例：既に確定済みの同じ報告）
      NothingToRecord
    deriving stock (Eq, Show)


-- | 詰め替えの問題があればドメインに届けずに止める。
requested :: Resolving a -> Either AppError a
requested = either (Left . InvalidRequest) Right . toEither
