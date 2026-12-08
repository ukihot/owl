-- | 補助科目の無効化（FR-MST-003）。削除せず、過去の明細の参照を保つ（MS4）。
module Owl.Application.Command.Chart.DeactivateSubaccount
    ( deactivateSubaccount
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Chart.DeactivateSubaccount
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Value (resolveReason, resolveSubaccountCode)
import Owl.Domain.Book (BookCommand (..), BookState, bookChart)
import Owl.Domain.Book.Account (AccountCommand (..))


deactivateSubaccount
    :: CommandEnv
    -> BookState
    -> DeactivateSubaccountRequest
    -> Either AppError (Committed DeactivateSubaccountResponse)
deactivateSubaccount env state request = do
    ((account, subaccount), reason) <-
        requested
            ( (,)
                <$> resolved (resolveSubaccountCode (bookChart state) (dsAccount request) (dsCode request))
                <*> resolved (resolveReason "reason" (dsReason request))
            )
    committed <-
        commitCommands env state (WriteAccount (DeactivateSubaccount account subaccount reason) :| [])
    pure (respond committed (const (DeactivateSubaccountResponse (dsCode request))))
