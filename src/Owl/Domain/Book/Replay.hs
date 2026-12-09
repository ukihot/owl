-- | Tx の記録と再生：帳簿の一致・親・重複の検査（設計書 4.3, 6.1）。
module Owl.Domain.Book.Replay
    ( TransactionError (..)
    , applyTransaction
    , replayTransaction
    )
where

import Control.Monad (unless, when)
import Data.Data (Data)
import Data.Foldable (for_, toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isJust)
import GHC.Generics (Generic)

import Owl.Domain.Book.Settings hiding (applyEvent)
import Owl.Domain.Book.State
import Owl.Domain.Book.Transaction
import Owl.Domain.Event
import Owl.Domain.Shared.Id


data TransactionError
    = ForeignTransaction BookId BookId
    | DuplicateTransaction (Id 'KTx)
    | WrongTransactionParent (Maybe (Id 'KTx))
    | MissingBookCreation
    | RepeatedBookCreation
    | UnappliedParent (Id 'KTx)
    | UnexpectedGenesis
    | EmptyTransaction
    | MergeWithEvents
    | MergeWithSingleParent
    deriving stock (Data, Eq, Generic, Show)


-- | コマンドの記録：親は現在の末端でなければならない（帳簿の最初の Tx は 'Genesis'）。
applyTransaction
    :: TxHeader -> NonEmpty DomainEvent -> BookState -> Either TransactionError BookState
applyTransaction header events state = do
    admit header (toList events) state
    when (txLink header /= maybe Genesis Follows (bookHead state)) do
        Left (WrongTransactionParent (bookHead state))
    replayTransaction header (toList events) state


{- | 保存した Tx を再生する。親がすべて適用済みであることだけを求めるので、分岐した系列と統合 Tx も再生できる。
順序の妥当性は 'linearize' が決める。
-}
replayTransaction :: TxHeader -> [DomainEvent] -> BookState -> Either TransactionError BookState
replayTransaction header events state = do
    case (txLink header, events) of
        (Merges (_ :| []) _, _) -> Left MergeWithSingleParent
        (Merges _ _, _ : _) -> Left MergeWithEvents
        (Merges _ _, []) -> Right ()
        (_, []) -> Left EmptyTransaction
        _ -> Right ()
    admit header events state
    case txLink header of
        Genesis -> when (hasAnyTransaction state) (Left UnexpectedGenesis)
        link -> for_ (txParents link) \p -> unless (hasTransaction p state) (Left (UnappliedParent p))
    when (any createsBook (if isJust (bookIdentity state) then events else drop 1 events)) do
        Left RepeatedBookCreation
    pure (recordTransaction header (foldl' applyEvent state events))
    where
        createsBook = \case
            BookEvent (BookCreated _) -> True
            _ -> False


-- | 帳簿の一致（最初の Tx は帳簿を作るイベントで始まる）と Tx の重複。
admit :: TxHeader -> [DomainEvent] -> BookState -> Either TransactionError ()
admit header events state = do
    case (bookIdentity state, events) of
        (Just book, _)
            | bookId book /= txBook header -> Left (ForeignTransaction (bookId book) (txBook header))
            | otherwise -> Right ()
        (Nothing, BookEvent (BookCreated book) : _)
            | bookId book == txBook header -> Right ()
            | otherwise -> Left (ForeignTransaction (bookId book) (txBook header))
        (Nothing, _) -> Left MissingBookCreation
    when (hasTransaction (txId header) state) do
        Left (DuplicateTransaction (txId header))
