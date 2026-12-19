{- | 読み取りモデル：逆仕訳の予定（設計書 6.24.4、MG11〜MG13）。

予定の状態はイベントから導出する。期首を過ぎても確定していない予定は
未処理として示す。
-}
module Query.ReversalView
    ( ReversalPlanStatus (..)
    , ReversalPlanView (..)
    , reversalView
    )
where

import Data.Maybe (isJust)
import Data.Time.Calendar (Day)

import Domain.Ledger.JournalEntry
    ( EntryId
    , LedgerState
    , Origin (..)
    , ReversalPlan (..)
    , entryId
    , findDraftEntries
    , findPostedEntries
    , origin
    , reversalPlan
    , reversedBy
    )
import Domain.Management (ManagementState, isReversalWithdrawn)


data ReversalPlanStatus
    = Planned
    | ReversalDrafted EntryId
    | ReversalPosted EntryId
    | WithdrawnPlan
    deriving stock (Eq, Show)


data ReversalPlanView = ReversalPlanView {
    rpvEntry :: EntryId
    , rpvReverseOn :: Day
    , rpvStatus :: ReversalPlanStatus
    , rpvOverdue :: Bool
    }
    deriving stock (Eq, Show)


reversalView :: Day -> ManagementState -> LedgerState -> [ReversalPlanView]
reversalView today state ledger =
    [ ReversalPlanView
        (entryId e)
        (reverseOn plan)
        status
        (status == Planned && reverseOn plan <= today)
    | e <- findPostedEntries ledger
    , Just plan <- [reversalPlan e]
    , let
        status
            | isReversalWithdrawn (entryId e) state || isJust (reversedBy e) =
                WithdrawnPlan
            | Just i <- postedReversal (entryId e) = ReversalPosted i
            | Just i <- draftedReversal (entryId e) = ReversalDrafted i
            | otherwise = Planned
    ]
    where
        postedReversal original =
            case [ entryId e
                 | e <- findPostedEntries ledger
                 , origin e == ScheduledReversalOf original
                 ] of
                i : _ -> Just i
                [] -> Nothing
        draftedReversal original =
            case [ entryId e
                 | e <- findDraftEntries ledger
                 , origin e == ScheduledReversalOf original
                 ] of
                i : _ -> Just i
                [] -> Nothing
