{- | 仮想帳簿（設計書 6.24.8、FR-MGT-008、MG16・MG17）。

仮想帳簿は正本の特定の時点を起点とし、その中だけのイベント列を持つ
端末ローカルの派生データである。正本の Tx にはせず、同期・バックアップの
対象にしない。状態は「起点の状態」＋「仮想帳簿のイベントの再生」で得る。
検証は正本と同じ 'Domain.Book.decide' を仮想帳簿の状態に対して呼ぶ。

締め・報告版の承認と交付・Membership・利用者の構成の変更は、正本でだけ
受け付ける。仮想帳簿の報告は承認・交付できない（MG17）。
正本への反映は、仮想帳簿のイベントを取り込まず、利用者が正本に対して
同じ操作をやり直す（現在の状態で検証し直す）。
-}
module Domain.Sandbox
    ( SandboxBook
    , sandboxId
    , sandboxName
    , sandboxBase
    , sandboxCreatedAt
    , sandboxEvents
    , sandboxEventCount
    , mkSandbox
    , SandboxError (..)
    , applySandboxCommand
    , sandboxState
    , approveSandboxReport
    , sandboxOutputLabel
    )
where

import Data.Data (Data)
import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import GHC.Generics (Generic)

import Data.Text qualified as T

import Domain.Book (BookCommand (..), BookError, BookState, applyEvent)
import Domain.Event (DomainEvent)
import Domain.Management.Tags (SandboxId)
import Domain.Shared.Id (Id, Kind (..))

import Domain.Book qualified as Book


data SandboxBook = SandboxBook {
    sandboxId :: SandboxId
    , sandboxName :: Text
    , sandboxBase :: Maybe (Id 'KTx)
    -- ^ 起点の Tx（正本の時点）
    , sandboxCreatedAt :: UTCTime
    , sandboxEvents :: [DomainEvent]
    }
    deriving stock (Data, Eq, Generic, Show)


mkSandbox :: SandboxId -> Text -> Maybe (Id 'KTx) -> UTCTime -> SandboxBook
mkSandbox i name base createdAt = SandboxBook i name base createdAt []


sandboxEventCount :: SandboxBook -> Int
sandboxEventCount = length . sandboxEvents


data SandboxError
    = -- | 正本でだけ受け付ける操作（締め・報告の承認／交付・Membership など）
      SandboxCommandForbidden Text
    | SandboxBookRejected [BookError]
    | SandboxReportNotApprovable
    deriving stock (Eq, Show)


-- | 起点の状態に仮想帳簿のイベントを再生した状態（派生として再導出可能）。
sandboxState :: BookState -> SandboxBook -> BookState
sandboxState base sandbox = foldl' applyEvent base (sandboxEvents sandbox)


{- | 仮想帳簿へコマンドを適用する（MG16）。

正本の状態は引数として読むだけで、返り値は仮想帳簿だけである。
正本の保存・Manifest・同期の状態には触れない。
-}
applySandboxCommand
    :: BookState -> SandboxBook -> BookCommand -> Either SandboxError SandboxBook
applySandboxCommand base sandbox command = case forbidden command of
    Just what -> Left (SandboxCommandForbidden what)
    Nothing ->
        case Book.decide command (sandboxState base sandbox) of
            Left errors -> Left (SandboxBookRejected errors)
            Right events ->
                Right sandbox {sandboxEvents = sandboxEvents sandbox <> events}
    where
        forbidden = \case
            WriteClosing {} -> Just "closing"
            ApproveReport {} -> Just "approve-report"
            IssueReport {} -> Just "issue-report"
            FinalizeReport {} -> Just "finalize-report"
            AmendReport {} -> Just "amend-report"
            WriteMembership {} -> Just "membership"
            WriteActor {} -> Just "actor"
            CreateBook {} -> Just "create-book"
            _ -> Nothing


-- | 仮想帳簿の報告は承認・交付できない（MG17）。
approveSandboxReport :: SandboxBook -> Either SandboxError ()
approveSandboxReport _ = Left SandboxReportNotApprovable


-- | 仮想帳簿から出す財務情報に必ず付ける表示（MG17）。
sandboxOutputLabel :: SandboxBook -> Text
sandboxOutputLabel sandbox =
    "sandbox:"
        <> sandboxName sandbox
        <> " base:"
        <> maybe "genesis" (T.pack . show) (sandboxBase sandbox)
