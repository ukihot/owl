{- | 開いている帳簿：純粋なユースケースを包む IO の外殻（Functional Core, Imperative Shell。設計書 3.2）。

帳簿を読み込み（'openBook'）、ユースケースに時計・時間帯・新しい識別子・主体を渡し、確定した Tx を
Canonical Store に追記する（'runUseCase'）。ドメインとユースケースは永続化を知らず、状態を引数で受け取って
イベントと新しい状態を返すだけである。読込と追記はここで一度ずつ行う（設計書 10.3）。
プレゼンテーション層が使ってよい Infrastructure はこのモジュールだけで、@Store.*@ を直接使わない。
-}
module Owl.Infrastructure.OpenBook
    ( OpenBook (..)
    , Failure (..)
    , StoreError (..)
    , openBook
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
import Owl.Infrastructure.Store.Tx (StoreError (..), appendTx, loadBook, txFiles)


data OpenBook = OpenBook
    { openedRoot :: FilePath
    , openedActor :: Actor
    , openedTips :: [Id 'KTx]
    -- ^ 読み込んだ時点の末端。保存のときに変わっていないことを確かめる（E-STO-002）
    , openedDiverged :: Bool
    , openedState :: BookState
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
openBook :: Actor -> FilePath -> IO (Either StoreError OpenBook)
openBook actor root = do
    files <- txFiles root
    if null files
        then pure (Right (OpenBook root actor [] False emptyBookState))
        else
            fmap
                (\(lineage, state) -> OpenBook root actor (toList (lineageTips lineage)) (isDiverged lineage) state)
                <$> loadBook root


{- | ユースケースを実行し、確定した Tx を保存する。拒否・保存の失敗では帳簿もセッションも変わらない。
ponytail: 時間帯は端末のもの。帳簿の時間帯（IANA 名）への変換は時間帯データベースを入れるときに行う。
-}
runUseCase
    :: OpenBook
    -> (CommandEnv -> BookState -> Either AppError (Committed r))
    -> IO (Either Failure (OpenBook, r))
runUseCase session useCase
    | openedDiverged session = pure (Left Diverged)
    | otherwise = do
        now <- getCurrentTime
        zone <- getTimeZone now
        ids <- newIdSupply
        case useCase (CommandEnv (openedActor session) now zone (mkIdSupply ids)) (openedState session) of
            Left e -> pure (Left (Refused e))
            Right c -> do
                saved <-
                    appendTx (openedRoot session) (openedTips session) (committedTx c) (toList (committedEvents c))
                pure case saved of
                    Left e -> Left (NotSaved e)
                    Right _ ->
                        Right
                            ( session {openedTips = [txId (committedTx c)], openedState = committedState c}
                            , committedResponse c
                            )
