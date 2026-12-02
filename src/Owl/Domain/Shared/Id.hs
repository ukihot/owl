-- | 識別子（設計書 5.2）。UUIDv7 を幽霊型で種別ごとに区別する。
module Owl.Domain.Shared.Id
    ( Kind (..)
    , Id (..)
    , HasPrefix (..)
    , displayId
    , parseId
    )
where

import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.UUID.Types (UUID)

import Data.Text qualified as T
import Data.UUID.Types qualified as UUID


data Kind
    = KEvidence
    | KImport
    | KObservation
    | KFact
    | KDecision
    | KJournal
    | KClearing
    | KReconciliation
    | KClose
    | KReport
    | KAccount
    | KResource
    | KTx
    | KBook
    | KLink


newtype Id (k :: Kind) = Id UUID
    deriving stock (Eq, Ord, Show)


class HasPrefix (k :: Kind) where
    prefix :: Proxy k -> Text


instance HasPrefix 'KEvidence where prefix _ = "EVD"


instance HasPrefix 'KImport where prefix _ = "IMP"


instance HasPrefix 'KObservation where prefix _ = "OBS"


instance HasPrefix 'KFact where prefix _ = "EVT"


instance HasPrefix 'KDecision where prefix _ = "DEC"


instance HasPrefix 'KJournal where prefix _ = "JE"


instance HasPrefix 'KClearing where prefix _ = "CLR"


instance HasPrefix 'KReconciliation where prefix _ = "REC"


instance HasPrefix 'KClose where prefix _ = "CLS"


instance HasPrefix 'KReport where prefix _ = "RPT"


instance HasPrefix 'KAccount where prefix _ = "AC"


instance HasPrefix 'KResource where prefix _ = "AST"


instance HasPrefix 'KTx where prefix _ = "TX"


instance HasPrefix 'KBook where prefix _ = "BOOK"


instance HasPrefix 'KLink where prefix _ = "LNK"


-- | 表示形式：接頭辞と UUID 末尾 8 桁（乱数部）。
displayId :: forall k. HasPrefix k => Id k -> Text
displayId (Id u) = prefix (Proxy @k) <> "-" <> T.takeEnd 8 (UUID.toText u)


-- | 正規形の UUID のみ受け付ける。ファイル名に使うためパス走査も防ぐ（NFR-SEC-004）。
parseId :: Text -> Maybe (Id k)
parseId = fmap Id . UUID.fromText
