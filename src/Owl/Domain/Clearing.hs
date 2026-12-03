{- | 消込のコマンド処理（設計書 6.9）。

ここではコマンドをエンティティのメソッドとドメインサービスに振り分けるだけで、業務規則を持たない。
-}
module Owl.Domain.Clearing
    ( module Owl.Domain.Clearing.Clearing
    , module Owl.Domain.Clearing.OpenItem
    , module Owl.Domain.Clearing.ClearingService
    , ClearingCommand (..)
    , decide
    )
where

import Data.Data (Data)
import GHC.Generics (Generic)

import Owl.Domain.Clearing.Clearing
import Owl.Domain.Clearing.ClearingService
import Owl.Domain.Clearing.OpenItem
import Owl.Domain.Shared.Reason


data ClearingCommand
    = RecordClearing ClearingId ClearingInput
    | CancelClearing ClearingId Reason
    | -- | 旧消込の識別子、新しい消込の識別子、新しい内容、訂正理由
      CorrectClearing ClearingId ClearingId ClearingInput Reason
    deriving stock (Data, Eq, Generic, Show)


decide
    :: ClearingContext -> ClearingCommand -> ClearingState -> Either [ClearingError] [ClearingEvent]
decide ctx cmd state = case cmd of
    RecordClearing i ci -> do
        validateUnusedId i
        c <- createClearing i Nothing ci
        [ClearingRecorded c] <$ validateNone (validateClearing ctx state c)
    CancelClearing i r -> do
        c <- findExisting i
        _ <- cancelClearing r c
        [ClearingCancelled i r] <$ validateNone (validateCancellation ctx c)
    CorrectClearing old new ci r -> do
        c <- findExisting old
        _ <- cancelClearing r c
        validateNone (validateCancellation ctx c)
        validateUnusedId new
        replacement <- createClearing new (Just old) ci
        -- 旧消込を取り消した後の状態に対して新しい消込を検証する（解放された金額を再利用できる）
        let
            afterCancel = applyEvent state (ClearingCancelled old r)
        [ClearingCancelled old r, ClearingRecorded replacement]
            <$ validateNone (validateClearing ctx afterCancel replacement)
    where
        findExisting i = maybe (Left [ClearingNotFound i]) Right (findClearing i state)
        validateUnusedId i = maybe (Right ()) (const (Left [DuplicateClearingId i])) (findClearing i state)
        validateNone errs = if null errs then Right () else Left errs
