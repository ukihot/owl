{- | 減価償却の計算と償却仕訳の生成（FR-AST-005）。償却の対象と金額はドメインが決め、
利用者が確定を明示したときだけ確定する。既に生成済みの月は生成しない。
-}
module Application.Command.Asset.RunDepreciation
    ( runDepreciation
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Asset.RunDepreciation
import Application.Port.Resolve.Reference (displayDecisionIn, displayEntryIn, displayResourceIn)
import Domain.Asset (AssetCommand (..), allResources, resourceId)
import Domain.Book (BookCommand (..), BookState, bookAssets, bookDecisions, bookLedger)
import Domain.Ledger.Journal (findEntry)
import Domain.Period.FiscalYear (PeriodId (..))


runDepreciation
    :: CommandEnv
    -> BookState
    -> RunDepreciationRequest
    -> Either AppError (Committed RunDepreciationResponse)
runDepreciation env state request = do
    committed <-
        commitCommands
            env
            state
            (WriteAsset (RunDepreciation period (rdpDate request) ids (rdpPost request)) :| [])
    pure $
        respond committed $ \after ->
            RunDepreciationResponse
                [ DepreciationEntry
                    (displayResourceIn (bookAssets after) resource)
                    (displayDecisionIn (bookDecisions after) decision)
                    (displayEntryIn (bookLedger after) entry)
                | (resource, (decision, entry)) <- Map.toList ids
                , Just _ <- [findEntry entry (bookLedger after)]
                ]
    where
        period = PeriodId (T.strip (rdpPeriod request))
        -- 償却の対象になり得るすべての資源に識別子を用意する。使わなかった識別子は捨てる
        ids =
            Map.fromList
                [ (resourceId resource, (freshId (2 * k + 1) env, freshId (2 * k + 2) env))
                | (k, resource) <- zip [0 ..] (allResources (bookAssets state))
                ]
