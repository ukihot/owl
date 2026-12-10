-- | 補助科目のコード・名称の変更（FR-MST-003）。識別子は変わらず、既存の明細の参照も変わらない（MS3）。
module Application.Command.Chart.ChangeSubaccount
    ( changeSubaccount
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Chart.ChangeSubaccount
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Value (resolveReason, resolveSubaccountCode)
import Domain.Book (BookCommand (..), BookState, bookChart)
import Domain.Book.Account (AccountCommand (..))


changeSubaccount
    :: CommandEnv
    -> BookState
    -> ChangeSubaccountRequest
    -> Either AppError (Committed ChangeSubaccountResponse)
changeSubaccount env state request = do
    ((account, subaccount), reason) <-
        requested
            ( (,)
                <$> resolved (resolveSubaccountCode chart (csAccount request) (csCode request))
                <*> resolved (resolveReason "reason" (csReason request))
            )
    committed <-
        commitCommands
            env
            state
            ( WriteAccount (ChangeSubaccount account subaccount (csNewCode request) (csNewName request) reason)
                :| []
            )
    pure (respond committed (const (ChangeSubaccountResponse (csNewCode request))))
    where
        chart = bookChart state
