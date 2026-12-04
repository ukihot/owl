{- | 開いている帳簿（プレゼンテーション層の配線）。

ユースケースに時計・時間帯・新しい識別子・主体を渡し、確定した Tx を Canonical Store に保存する。
ユースケースは純粋で、保存はここで一度だけ行う（設計書 10.3）。
-}
module Owl.Interface.Session
    ( Session (..)
    , Failure (..)
    , openSession
    , runUseCase
    )
where

import Data.Foldable (toList)
import Data.Time.Clock (getCurrentTime)
import Data.Time.LocalTime (getTimeZone)

import Owl.Application.Command.Env (CommandEnv (..), Committed (..), mkIdSupply)
import Owl.Application.Command.Error (AppError)
import Owl.Domain.Book (BookState, TxHeader (..), emptyBookState)
import Owl.Domain.Book.Transaction (Lineage (..), isDiverged)
import Owl.Domain.Shared.Actor (Actor)
import Owl.Domain.Shared.Id (Id, Kind (..))
import Owl.Infrastructure.IdGen (newIdSupply)
import Owl.Infrastructure.TxStore (StoreError (..), loadBook, saveTx, txFiles)


data Session = Session
    { sessionRoot :: FilePath
    , sessionActor :: Actor
    , sessionTips :: [Id 'KTx]
    -- ^ 読み込んだ時点の末端。保存のときに変わっていないことを確かめる（E-STO-002）
    , sessionDiverged :: Bool
    , sessionState :: BookState
    }


data Failure
    = -- | ユースケースが拒否した（帳簿は変わらない）
      Refused AppError
    | -- | 保存できなかった（帳簿は変わらない）
      NotSaved StoreError
    | -- | 分岐したままの帳簿には書き込まない（E-STO-004）
      Diverged
    deriving stock (Eq, Show)


-- | 帳簿のフォルダを開く。Tx が一つもなければ、まだ作られていない帳簿として開く。
openSession :: Actor -> FilePath -> IO (Either StoreError Session)
openSession actor root = do
    files <- txFiles root
    if null files
        then pure (Right (Session root actor [] False emptyBookState))
        else
            fmap
                (\(lineage, state) -> Session root actor (toList (lineageTips lineage)) (isDiverged lineage) state)
                <$> loadBook root


{- | ユースケースを実行し、確定した Tx を保存する。拒否・保存の失敗では帳簿もセッションも変わらない。
ponytail: 時間帯は端末のもの。帳簿の時間帯（IANA 名）への変換は時間帯データベースを入れるときに行う。
-}
runUseCase
    :: Session
    -> (CommandEnv -> BookState -> Either AppError (Committed r))
    -> IO (Either Failure (Session, r))
runUseCase session useCase
    | sessionDiverged session = pure (Left Diverged)
    | otherwise = do
        now <- getCurrentTime
        zone <- getTimeZone now
        ids <- newIdSupply
        case useCase (CommandEnv (sessionActor session) now zone (mkIdSupply ids)) (sessionState session) of
            Left e -> pure (Left (Refused e))
            Right c -> do
                saved <-
                    saveTx (sessionRoot session) (sessionTips session) (committedTx c) (toList (committedEvents c))
                pure case saved of
                    Left e -> Left (NotSaved e)
                    Right _ ->
                        Right
                            ( session {sessionTips = [txId (committedTx c)], sessionState = committedState c}
                            , committedResponse c
                            )
