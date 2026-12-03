{- | 複数の帳簿コマンドを一つの Tx にまとめる（全か無か。NFR-REL-001, INV-014）。

後のコマンドは、前のコマンドのイベントを仮に適用した状態で判断する。
どれか一つでも拒否されれば何も返さない。業務規則はすべてドメインの 'decide' が持つ。
-}
module Owl.Application.Command.Run
    ( commitCommands
    , respond
    )
where

import Control.Monad (foldM)
import Data.Bifunctor (first)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty, nonEmpty)

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Domain.Book
    ( BookCommand (..)
    , BookState
    , TxHeader (..)
    , TxLink (..)
    , applyEvent
    , applyTransaction
    , bookHead
    , bookIdentity
    , decide
    )
import Owl.Domain.Book.Settings (BookEvent (..), BookId, bookId)
import Owl.Domain.Event (DomainEvent (..))


commitCommands :: CommandEnv -> BookState -> NonEmpty BookCommand -> Either AppError (Committed ())
commitCommands env state commands = do
    (_, events) <- first Rejected (foldM step (state, []) (toList commands))
    planned <- maybe (Left NothingToRecord) Right (nonEmpty events)
    book <- maybe (Left (Rejected [])) Right (bookOf planned)
    let
        header =
            TxHeader
                { txBook = book
                , txId = txIdOf env
                , txLink = maybe Genesis Follows (bookHead state)
                , txActor = envActor env
                , txRecordedAt = envRecordedAt env
                }
    committed <- first TransactionRejected (applyTransaction header planned state)
    pure (Committed header planned committed ())
    where
        -- 前のコマンドのイベントを仮に適用した状態で、次のコマンドを判断する
        step (provisional, done) command = do
            new <- decide command provisional
            pure (foldl' applyEvent provisional new, done <> new)
        bookOf planned = case bookIdentity state of
            Just existing -> Just (bookId existing)
            Nothing -> createdBook planned


createdBook :: NonEmpty DomainEvent -> Maybe BookId
createdBook planned = case [bookId book | BookEvent (BookCreated book) <- toList planned] of
    book : _ -> Just book
    [] -> Nothing


-- | 確定後の状態から応答を作る（表示形式は確定後の帳簿内で一意になるように決める）。
respond :: Committed () -> (BookState -> r) -> Committed r
respond committed make = make (committedState committed) <$ committed
