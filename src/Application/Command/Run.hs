{- | 複数の帳簿コマンドを一つの Tx にまとめる（全か無か。NFR-REL-001, INV-014）。

後のコマンドは、前のコマンドのイベントを仮に適用した状態で判断する。
どれか一つでも拒否されれば何も返さない。業務規則はすべてドメインの 'decide' が持つ。
-}
module Application.Command.Run
    ( commitCommands
    , respond
    )
where

import Control.Monad (foldM)
import Data.Bifunctor (first)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty, nonEmpty)

import Application.Command.Env
import Application.Command.Error
import Domain.Actor.Approval
    ( ActorClaim (..)
    , Operation (..)
    , approvedActor
    , approvedEpoch
    , approvedIsVerified
    , authorizeOperation
    )
import Domain.Actor.Registry (ActorError (..), ApprovalFlaw (..), ApprovalPolicy (..), policyAt)
import Domain.Book
    ( BookCommand (..)
    , BookError (..)
    , BookState
    , TxHeader (..)
    , TxLink (..)
    , applyEvent
    , applyTransaction
    , bookActors
    , bookHead
    , bookIdentity
    , bookMembership
    , decide
    )
import Domain.Book.Settings (BookEvent (..), BookId, bookId)
import Domain.Closing (ClosingCommand (..))
import Domain.Event (DomainEvent (..))
import Domain.Membership (MembershipCommand (..), membershipEpoch)
import Domain.Shared.Actor (Actor (..))


commitCommands :: CommandEnv -> BookState -> NonEmpty BookCommand -> Either AppError (Committed ())
commitCommands env state commands = do
    checkApproval env state commands
    (_, reversed) <- first Rejected (foldM step (state, []) (toList commands))
    planned <- maybe (Left NothingToRecord) Right (nonEmpty (reverse reversed))
    book <- maybe (Left (Rejected [])) Right (bookOf planned)
    let
        header =
            TxHeader {
                txBook = book
                , txId = txIdOf env
                , txLink = maybe Genesis Follows (bookHead state)
                , txActor = envActor env
                , txRecordedAt = envRecordedAt env
                }
    committed <- first TransactionRejected (applyTransaction header planned state)
    pure (Committed header planned committed (envCredentialProofs env) ())
    where
        -- 前のコマンドのイベントを仮に適用した状態で、次のコマンドを判断する
        step (provisional, done) command = do
            new <- decide command provisional
            pure (foldl' applyEvent provisional new, foldl' (flip (:)) done new)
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


{- | 本人確認を求める操作の権限を、Tx を確定する唯一の入口で確かめる（6.25.5）。

下書き（'envDraft'）では対象を決めるためだけに通し、確定では検証済みの承認が
なければ拒否する。本人確認ができないときに承認なしの確定へ切り替えない（AU5）。
利用者の登録簿の操作は 'Domain.Actor.decide' が判定する。
-}
checkApproval :: CommandEnv -> BookState -> NonEmpty BookCommand -> Either AppError ()
checkApproval env state commands = case bookActors state of
    Nothing -> Right ()
    Just registry
        | envDraft env -> Right ()
        | otherwise -> do
            case envApproval env of
                Just by
                    | not (approvedIsVerified by) ->
                        Left (Rejected [BookActorError ApprovalMissing])
                    | approvedEpoch by /= epoch ->
                        Left (Rejected [BookActorError (ApprovalInvalid OtherEpoch)])
                _ -> Right ()
            mapM_ checkOperation (toList commands)
        where
            epoch = membershipEpoch (bookMembership state)
            checkOperation command = case operationOf command of
                Nothing -> Right ()
                Just operation -> do
                    first
                        (Rejected . map BookActorError)
                        (authorizeOperation registry epoch operation (envApproval env))
                    -- 主体は承認した利用者でなければならない（方針が求めるとき）
                    case (policyAt epoch registry, envActor env, envApproval env) of
                        (ApprovalOptional, _, _) -> Right ()
                        (_, User (Approved actor _), Just by)
                            | actor == approvedActor by -> Right ()
                        _ ->
                            Left
                                ( Rejected
                                    [BookActorError ApprovalMissing]
                                )


-- | コマンドが本人確認を求める操作かどうか（6.25.5）。
operationOf :: BookCommand -> Maybe Operation
operationOf = \case
    WriteMembership _ command -> case command of
        InvitePeer {} -> Just PeerAdministration
        AddPeer {} -> Just PeerAdministration
        ChangePeerRole {} -> Just PeerAdministration
        RevokePeer {} -> Just PeerAdministration
        RecordDataKeyRotation {} -> Just DataKeyRotation
        _ -> Nothing
    WriteClosing _ command -> case command of
        ClosePeriod {} -> Just PeriodClosing
        CloseYear {} -> Just PeriodClosing
        ReopenClose {} -> Just PeriodClosing
    AdoptPolicy _ -> Just AccountingPolicyChange
    Redact _ -> Just Redaction
    _ -> Nothing
