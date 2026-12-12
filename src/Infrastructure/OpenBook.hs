{- | 開いている帳簿：純粋なユースケースを包む IO の外殻（Functional Core, Imperative Shell。設計書 3.2）。

帳簿を読み込み（'openBook'）、ユースケースに時計・時間帯・新しい識別子・主体を渡し、確定した Tx を
Canonical Store に追記する（'runUseCase'）。ドメインとユースケースは永続化を知らず、状態を引数で受け取って
イベントと新しい状態を返すだけである。読込と追記はここで一度ずつ行う（設計書 10.3）。
プレゼンテーション層が使ってよい Infrastructure はこのモジュールだけで、@Store.*@ を直接使わない。
-}
module Infrastructure.OpenBook
    ( OpenBook (..)
    , Failure (..)
    , StoreError (..)
    , StoreReason (..)
    , IntegrityProblem (..)
    , LoadReport (..)
    , openBook
    , KeyStore
    , osKeyStore
    , runUseCase

      -- * 帳簿の検査・ロックの解除・バックアップと復元（9.4・9.5.3・9.14）
    , BookCheck (..)
    , checkBook
    , LockOwner (..)
    , unlockBook
    , BackupError (..)
    , BackupDamage (..)
    , BackupReport (..)
    , RestoreReport (..)
    , backupBook
    , verifyBackup
    , restoreBook
    , initializeBook
    , migrateBook
    , RecoveryCode
    , newRecoveryCode
    , recoveryWords
    , prepareBook
    , confirmWord
    , displayRecoveryCode
    , readRecoveryCode
    , recoverBookKeys
    , rotateBookKeys
    )
where

import Data.Foldable (toList)
import Data.Time.Clock (getCurrentTime)
import Data.Time.LocalTime (getTimeZone)
import Data.UUID.Types (UUID)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Application.Command.Env (CommandEnv (..), Committed (..), mkIdSupply)
import Application.Command.Error (AppError)
import Domain.Book (BookState, TxHeader (..))
import Domain.Book.Transaction (isDiverged)
import Domain.Shared.Actor (Actor)
import Domain.Shared.Digest (digestHex)
import Domain.Shared.Id (Id (..), Kind (..))
import Infrastructure.Backup
    ( BackupDamage (..)
    , BackupError (..)
    , BackupReport (..)
    , RestoreReport (..)
    , backupBook
    , restoreBook
    , verifyBackup
    )
import Infrastructure.Crypto.KeyStore (KeyStore, osKeyStore)
import Infrastructure.Crypto.Recovery
    ( RecoveryCode
    , confirmWord
    , displayRecoveryCode
    , newRecoveryCode
    , readRecoveryCode
    , recoveryWords
    )
import Infrastructure.IdGen (newIdSupply)
import Infrastructure.Store.Initialize
    ( initializeBook
    , initializeBookWith
    , recoverBookKeys
    , rotateBookKeys
    )
import Infrastructure.Store.Manifest (Manifest (..))
import Infrastructure.Store.Migration (migrateBook)
import Infrastructure.Store.Tx
    ( IntegrityProblem (..)
    , LoadReport (..)
    , LockOwner (..)
    , StoreError (..)
    , StoreReason (..)
    , StoredBook (..)
    , appendTx
    , loadBook
    , storedTips
    , unlock
    )
import Query.NetworkPulse (TrustCheck (..))


data OpenBook = OpenBook {
    openedRoot :: FilePath
    , openedKeys :: KeyStore
    -- ^ この端末の鍵の置き場
    , openedPeer :: UUID
    -- ^ この端末（Manifest の持ち主）
    , openedActor :: Actor
    , openedRepository :: Maybe (Id 'KBook)
    , openedTips :: [Id 'KTx]
    -- ^ 読み込んだ時点の末端。保存のときに変わっていないことを確かめる（E-STO-002）
    , openedDiverged :: Bool
    , openedState :: BookState
    , openedReport :: LoadReport
    -- ^ 読込の照合の結果（9.4.2）。問題があれば照会だけができる
    , openedChecks :: [TrustCheck]
    -- ^ 直前の読込・保存で行った確認（右下に流す）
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
openBook :: KeyStore -> UUID -> Actor -> FilePath -> IO (Either StoreError OpenBook)
openBook keys peer actor root =
    fmap
        ( \b ->
            OpenBook
                root
                keys
                peer
                actor
                (storedBookId b)
                (storedTips b)
                (any isDiverged (storedLineage b))
                (storedState b)
                (storedReport b)
                (trustChecks b)
        )
        <$> loadBook keys root peer


{- | まだ鍵のない帳簿のフォルダに、確かめた復旧コードで鍵を作り、開き直す（9.8.5）。
鍵があれば何もせずそのまま返す。
-}
prepareBook :: OpenBook -> RecoveryCode -> IO (Either StoreError OpenBook)
prepareBook b code = case openedRepository b of
    Just _ -> pure (Right b)
    Nothing -> do
        made <- initializeBookWith (openedKeys b) (openedRoot b) (openedPeer b) code
        either
            (pure . Left)
            (const (openBook (openedKeys b) (openedPeer b) (openedActor b) (openedRoot b)))
            made


-- | 読み込んだ正本について、確かめたこと・確かめられなかったこと（9.4.2・9.4.3・9.5.3）。Tx がなければ何もない。
trustChecks :: StoredBook -> [TrustCheck]
trustChecks b
    | Map.null (storedTxs b) = [LeftoversFound (length left) | not (null left)]
    | otherwise =
        ( case reportProblems report of
            [] ->
                ChainVerified (Map.size (storedTxs b))
                    : SignaturesVerified (Map.size (storedTxs b))
                    : [ManifestMatched (manifestSeq m) (Map.size (manifestTips m)) | Just (m, _) <- [storedManifest b]]
            problems -> [IntegrityBroken (length problems)]
        )
            <> [ case (reportRollback report, reportSeenLost report) of
                    (Just (now, before), _) -> RollbackSuspected now before
                    (Nothing, True) -> RollbackUndetectable
                    (Nothing, False) -> NoRollback
               ]
            <> [PendingFound (length (reportPending report)) | not (null (reportPending report))]
            <> [UnreachableFound (length (reportUnreachable report)) | not (null (reportUnreachable report))]
            <> [LeftoversFound (length left) | not (null left)]
    where
        report = storedReport b
        left = reportLeftovers report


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
        let
            supply i = case (openedRepository session, openedTips session, i) of
                (Just (Id repository), [], 1) -> repository
                _ -> ids i
        case useCase (CommandEnv (openedActor session) now zone (mkIdSupply supply)) (openedState session) of
            Left e -> pure (Left (Refused e))
            Right c -> do
                saved <-
                    appendTx
                        (openedKeys session)
                        (openedRoot session)
                        (openedPeer session)
                        (openedTips session)
                        (committedTx c)
                        (toList (committedEvents c))
                pure case saved of
                    Left e -> Left (NotSaved e)
                    Right (number, digest) ->
                        Right
                            ( session {
                                openedTips = [txId (committedTx c)]
                                , openedState = committedState c
                                , -- 中断で残っていた Tx も、新しい Manifest に含めた
                                  openedReport = (openedReport session) {reportPending = []}
                                , openedChecks = [TxSealed number (T.take 12 (digestHex digest))]
                                }
                            , committedResponse c
                            )


-- | 帳簿の検査（@owl check@）の結果：正本の Tx の数・末端の数・照合の結果。
data BookCheck = BookCheck {
    checkedTxs :: Int
    , checkedTips :: Int
    , checkedReport :: LoadReport
    }
    deriving stock (Eq, Show)


-- | 正本をすべて読み込み、照合・線形化・再生する（9.6）。読めなければ 'StoreError'。
checkBook :: KeyStore -> UUID -> FilePath -> IO (Either StoreError BookCheck)
checkBook keys peer root =
    fmap (\b -> BookCheck (Map.size (storedTxs b)) (length (storedTips b)) (storedReport b))
        <$> loadBook keys root peer


-- | 中断で残ったロックを解除する（@owl unlock --force@）。解除したロックの保持者を返す。
unlockBook :: FilePath -> IO (Either StoreError (Maybe LockOwner))
unlockBook = unlock
