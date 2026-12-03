{- | 分岐した系列の統合（設計書 accounting-change-design §6.4・§6.5）。

Git の統合で Tx ファイルの和集合ができても、会計上はまだ統合されていない（分岐した系列のまま）。
ここで競合（MG1〜MG3）がないことを確かめ、イベントを持たない統合 Tx を作って初めて統合になる。
既存の Tx は書き換えない。競合は利用者が一方の系列を外して解決する。

純粋な関数で、保存は Infrastructure が行う。
-}
module Owl.Application.Command.Merge
    ( MergeError (..)
    , Merged (..)
    , mergeBranches
    , newErrors
    )
where

import Control.Monad (foldM, unless)
import Data.Bifunctor (first)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.Set (Set)
import Data.UUID.Types (UUID)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Owl.Application.Command.Env (CommandEnv (..), txIdOf)
import Owl.Domain.Book
import Owl.Domain.Event (DomainEvent, isBookWide, touchedRecords)
import Owl.Domain.Shared.Check
    ( CheckResult
    , CheckStatus (Error)
    , checkFindings
    , checkId
    , checkStatus
    , mkCheckResult
    )
import Owl.Domain.Shared.Id (Id, Kind (KTx))


data MergeError
    = MergeLineage [LineageError]
    | NothingToMerge
    | UnknownLocalTip (Id 'KTx)
    | -- | MG1：両方の系列が言及した記録
      SameRecords (NonEmpty UUID)
    | -- | MG2：帳簿全体に効く記録を含む、一方の系列だけの Tx
      BookWideChange (NonEmpty (Id 'KTx))
    | -- | MG3：統合した帳簿で新しく生じた Error
      MergedBookInvalid [CheckResult]
    | MergeReplayFailed TransactionError
    deriving stock (Eq, Show)


-- | 追記する統合 Tx と、統合後の状態。
data Merged = Merged
    { mergedTx :: TxHeader
    , mergedState :: BookState
    }
    deriving stock (Eq, Show)


{- | 統合を実行する端末の末端（@local@）の系列を先に、ほかの末端の系列をその後に並べる。

各系列だけにある Tx どうしで MG1・MG2 を判定し、確定した順序で再生した帳簿を検証する（MG3）。
-}
mergeBranches :: CommandEnv -> Id 'KTx -> [(TxHeader, [DomainEvent])] -> Either MergeError Merged
mergeBranches env local txs = do
    lineage <- first MergeLineage (linearize (map fst txs))
    unless (isDiverged lineage) (Left NothingToMerge)
    others <- case lineageTips lineage of
        tips
            | local `notElem` tips -> Left (UnknownLocalTip local)
            | otherwise -> maybe (Left NothingToMerge) Right (nonEmpty (filter (/= local) (toListNE tips)))
    book <- maybe (Left (UnknownLocalTip local)) (Right . txBook . fst) (Map.lookup local byId)
    let
        mine = ancestors local
        theirs = foldMap ancestors others
        inOrder ids = [tx | tx@(h, _) <- ordered, txId h `Set.member` ids]
        ordered = [(h, Map.findWithDefault [] (txId h) eventsOf) | h <- lineageOrder lineage]
        localOnly = inOrder (mine `Set.difference` theirs)
        incoming = inOrder (theirs `Set.difference` mine)
        touched branch = foldMap (foldMap touchedRecords . snd) branch
    -- MG1
    mapM_
        (Left . SameRecords)
        (nonEmpty (Set.toAscList (touched localOnly `Set.intersection` touched incoming)))
    -- MG2（どちらの系列にも Tx があることは、分岐していることから分かる）
    mapM_
        (Left . BookWideChange)
        (nonEmpty [txId h | (h, events) <- localOnly <> incoming, any isBookWide events])
    let
        header =
            TxHeader
                { txBook = book
                , txId = txIdOf env
                , txLink = Merges (local :| toListNE others) [txId h | (h, _) <- incoming]
                , txActor = envActor env
                , txRecordedAt = envRecordedAt env
                }
    mergedState <- replay (inOrder mine <> incoming <> [(header, [])])
    localState <- replay (inOrder mine)
    incomingState <- replay (inOrder theirs)
    case newErrors [localState, incomingState] mergedState of
        [] -> Right (Merged header mergedState)
        errors -> Left (MergedBookInvalid errors)
    where
        byId = Map.fromList [(txId h, (h, es)) | (h, es) <- txs]
        eventsOf = Map.map snd byId
        parentsOf i = maybe [] (txParents . txLink . fst) (Map.lookup i byId)
        ancestors :: Id 'KTx -> Set (Id 'KTx)
        ancestors i = go Set.empty [i]
            where
                go seen = \case
                    [] -> seen
                    x : rest
                        | x `Set.member` seen -> go seen rest
                        | otherwise -> go (Set.insert x seen) (parentsOf x <> rest)
        replay = first MergeReplayFailed . foldM (\s (h, es) -> replayTransaction h es s) emptyBookState
        toListNE (x :| xs) = x : xs


-- | 統合した帳簿の Error の指摘のうち、どの系列の帳簿にもなかったもの（MG3）。
newErrors :: [BookState] -> BookState -> [CheckResult]
newErrors before merged =
    [ mkCheckResult (checkId result) Error fresh
    | result <- checkBook emptyCheckInputs merged
    , checkStatus result == Error
    , let
        known =
            [ f
            | state <- before
            , r <- checkBook emptyCheckInputs state
            , checkId r == checkId result
            , f <- checkFindings r
            ]
        fresh = filter (`notElem` known) (checkFindings result)
    , not (null fresh)
    ]
