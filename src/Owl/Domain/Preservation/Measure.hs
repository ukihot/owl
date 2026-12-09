-- | 実施した保存措置（設計書 6.20.1・6.20.3, FR-PRS-003, FR-ETX-002）。追記のみの記録。
module Owl.Domain.Preservation.Measure
    ( RecordId
    , TamperMeasure (..)
    , isRecognizedTamperMeasure
    , MeasureKind (..)
    , PreservationRecord (..)
    )
where

import Data.Data (Data)
import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import GHC.Generics (Generic)

import Owl.Domain.Preservation.Obligation (ObligationId)
import Owl.Domain.Shared.Actor (Actor)
import Owl.Domain.Shared.Id
import Owl.Domain.Storage (LocationId)


type RecordId = Id 'KPreservationRecord


{- | 電子取引データの真実性を確保する措置（電子帳簿保存法施行規則 4 条 1 項 1〜4 号）。

'SpecifiedRecordSystem' は、令和 7 年度改正で設けられた、国税庁長官が定める基準に適合するシステムで送受信・保存する
特定電磁的記録（令和 9 年 1 月 1 日以後に施行）。訂正削除の履歴が残る（又は訂正削除ができない）システムでの授受と保存を含む。
'OtherMeasure' は規則に定める措置として評価できない（要確認）。OWL の追記型の記録やハッシュの一致は措置に数えない。
-}
data TamperMeasure
    = TimestampReceived
    | TimestampApplied
    | CorrectionHistorySystem
    | -- | 訂正削除の防止に関する事務処理規程（規程の証憑）
      ProcessingRegulation (Id 'KEvidence)
    | SpecifiedRecordSystem
    | OtherMeasure Text
    deriving stock (Data, Eq, Generic, Show)


isRecognizedTamperMeasure :: TamperMeasure -> Bool
isRecognizedTamperMeasure = \case
    OtherMeasure _ -> False
    _ -> True


data MeasureKind
    = OriginalCaptured
    | OriginalStored
    | IntegrityVerified
    | StorageRetentionConfigured
    | AccessTested
    | BackupVerified
    | SearchIndexBuilt
    | CorrectionRecorded
    | DeletionPrevented
    | ExportedForInspection
    | TamperPrevention TamperMeasure
    deriving stock (Data, Eq, Generic, Show)


-- | 実施した保存措置（利用者の申告を含む）。
data PreservationRecord = PreservationRecord
    { recordId :: RecordId
    , recordEvidence :: Id 'KEvidence
    , recordObligation :: Maybe ObligationId
    , recordMeasure :: MeasureKind
    , recordPerformedAt :: UTCTime
    , recordPerformedBy :: Actor
    , recordDetail :: Text
    , recordLocation :: Maybe LocationId
    }
    deriving stock (Data, Eq, Generic, Show)
