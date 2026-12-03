{- | Tx のヘッダと親子関係、保存された Tx の線形化（設計書 accounting-change-design §6.1・§6.3）。

再生の順序の根拠は親子関係（'TxLink'）だけとする（DR-013）。ファイルの列挙順・記録日時・Git のコミットには依存しない。
-}
module Owl.Domain.Book.Transaction
    ( TxLink (..)
    , txParents
    , TxHeader (..)
    , Lineage (..)
    , isDiverged
    , LineageError (..)
    , linearize
    )
where

import Control.Monad (guard)
import Data.Data (Data)
import Data.Foldable (toList)
import Data.Graph (SCC (..), flattenSCC, stronglyConnComp)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Time.Clock (UTCTime)
import GHC.Generics (Generic)

import Data.Map qualified as Map
import Data.Set qualified as Set

import Owl.Domain.Book.Settings (BookId)
import Owl.Domain.Shared.Actor (Actor)
import Owl.Domain.Shared.Id


{- | 親子関係。統合 Tx は親が 2 つ以上で、最初の親の系列に含まれない Tx を再生する順に並べた @order@ を持つ。
統合 Tx はイベントを持たない。
-}
data TxLink
    = Genesis
    | Follows (Id 'KTx)
    | Merges (NonEmpty (Id 'KTx)) [Id 'KTx]
    deriving stock (Data, Eq, Generic, Show)


txParents :: TxLink -> [Id 'KTx]
txParents = \case
    Genesis -> []
    Follows p -> [p]
    Merges (p :| ps) _ -> p : ps


data TxHeader = TxHeader
    { txBook :: BookId
    , txId :: Id 'KTx
    , txLink :: TxLink
    , txActor :: Actor
    , txRecordedAt :: UTCTime
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 再生の順序と末端。末端が 2 つ以上なら分岐しており、更新を拒否する（E-STO-004）。
data Lineage = Lineage
    { lineageOrder :: [TxHeader]
    , lineageTips :: NonEmpty (Id 'KTx)
    }
    deriving stock (Data, Eq, Generic, Show)


isDiverged :: Lineage -> Bool
isDiverged = \case
    Lineage _ (_ :| rest) -> not (null rest)


data LineageError
    = DuplicateTx (Id 'KTx)
    | -- | 子と、見つからない親
      MissingParent (Id 'KTx) (Id 'KTx)
    | NoGenesis
    | MultipleGenesis [Id 'KTx]
    | CyclicTx [Id 'KTx]
    | -- | 親が一つ、または order が「最初の親の系列にない Tx」の再生可能な並びでない
      InvalidMerge (Id 'KTx)
    deriving stock (Data, Eq, Generic, Show)


{- | 保存された Tx の集合から再生の順序を決める。列挙の順序には依存しない。

* 通常の Tx は親の系列の後に、統合 Tx は最初の親の系列・@order@ の順に並べた後に置く。
* 末端が 2 つ以上（分岐して統合されていない）なら、照会のためだけに、各系列の最初の Tx の UUID 順に並べる。
-}
linearize :: [TxHeader] -> Either [LineageError] Lineage
linearize headers = do
    let
        table = Map.fromList [(txId h, h) | h <- headers]
        duplicates =
            [ DuplicateTx i
            | (i, n) <- Map.toList (Map.fromListWith (+) [(txId h, 1 :: Int) | h <- headers])
            , n > 1
            ]
        missing = [MissingParent (txId h) p | h <- headers, p <- txParents (txLink h), Map.notMember p table]
        genesis = case [txId h | h <- headers, txLink h == Genesis] of
            [] -> [NoGenesis]
            [_] -> []
            many -> [MultipleGenesis many]
    refuse (duplicates <> missing <> genesis)
    refuse
        [ CyclicTx (map txId (flattenSCC scc))
        | scc <- stronglyConnComp [(h, txId h, txParents (txLink h)) | h <- Map.elems table]
        , isCyclic scc
        ]
    let
        parents = Set.fromList (concatMap (txParents . txLink) headers)
    tips <- case filter (`Set.notMember` parents) (Map.keys table) of
        t : ts -> Right (t :| ts)
        [] -> Left [NoGenesis]
    -- 各 Tx までの系列（逆順）。循環がないことを確かめた後なので、遅延評価の表は停止する
    let
        chains = Map.map chainOf table
        chain i = fromMaybe (Left [NoGenesis]) (Map.lookup i chains)
        chainOf h = case txLink h of
            Genesis -> Right [h]
            Follows p -> (h :) <$> chain p
            Merges (p :| ps) order -> do
                base <- chain p
                others <- traverse chain ps
                let
                    placed = Set.fromList (map txId base)
                    expected = Set.fromList (map txId (concat others)) `Set.difference` placed
                case (ps, mergeOrder placed order) of
                    (_ : _, Just added)
                        | Set.fromList order == expected && length order == Set.size expected ->
                            Right (h : reverse added <> base)
                    _ -> Left [InvalidMerge (txId h)]
        -- order の各 Tx は、親がすべて先に並んでいなければならない
        mergeOrder placed = \case
            [] -> Just []
            i : is -> do
                h <- Map.lookup i table
                guard (all (`Set.member` placed) (txParents (txLink h)))
                (h :) <$> mergeOrder (Set.insert i placed) is
    ordered <- traverse (fmap reverse . chain) tips
    pure (Lineage (interleave ordered) tips)
    where
        refuse = \case
            [] -> Right ()
            errors -> Left errors
        isCyclic = \case
            AcyclicSCC _ -> False
            _ -> True


-- | 各末端の系列を、まだ並べていない最初の Tx の UUID が小さい順に、重ならないように連ねる。
interleave :: NonEmpty [TxHeader] -> [TxHeader]
interleave = go Set.empty . toList
    where
        go seen = \case
            [] -> []
            chains ->
                let
                    fresh = [filter ((`Set.notMember` seen) . txId) c | c <- chains]
                    keyed = sortOn (fmap txId . listToMaybe . fst) (zip fresh chains)
                in
                    case keyed of
                        (next, _) : rest -> next <> go (foldr (Set.insert . txId) seen next) (map snd rest)
                        [] -> []
