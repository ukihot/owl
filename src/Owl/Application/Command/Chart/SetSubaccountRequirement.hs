-- | 補助科目の指定を必須にするかの設定（FR-MST-003）。設定は転記の時点で効き、過去の明細に遡及しない（A9）。
module Owl.Application.Command.Chart.SetSubaccountRequirement
    ( setSubaccountRequirement
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Chart.SetSubaccountRequirement
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Value (resolveAccount, resolveReason)
import Owl.Domain.Book (BookCommand (..), BookState, bookChart)
import Owl.Domain.Book.Account (AccountCommand (..), SubaccountRequirement (..))


setSubaccountRequirement
    :: CommandEnv
    -> BookState
    -> SetSubaccountRequirementRequest
    -> Either AppError (Committed SetSubaccountRequirementResponse)
setSubaccountRequirement env state request = do
    (account, reason) <-
        requested
            ( (,)
                <$> resolved (resolveAccount (bookChart state) (srAccount request))
                <*> resolved (resolveReason "reason" (srReason request))
            )
    let
        requirement = if srRequired request then Required else Optional
    committed <-
        commitCommands env state (WriteAccount (SetSubaccountRequirement account requirement reason) :| [])
    pure (respond committed (const (SetSubaccountRequirementResponse (srAccount request))))
