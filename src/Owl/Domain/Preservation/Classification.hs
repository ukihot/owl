-- | 法令上の保存区分と、その判定（設計書 6.20.2, FR-PRS-001）。値オブジェクト。
module Owl.Domain.Preservation.Classification
    ( PreservationProfile (..)
    , isStatutory
    , classify
    , ClassificationBasis (..)
    , Classification (..)
    , deriveClassification
    )
where

import Data.Data (Data)
import GHC.Generics (Generic)

import Owl.Domain.Evidence (AcquisitionMethod (..))
import Owl.Domain.Shared.Reason (Reason)


-- | 法令上の保存区分。書類の業務上の種類とは別。
data PreservationProfile
    = ElectronicTransactionPreservation
    | ScannerPreservation
    | ElectronicBookPreservation
    | TaxDocumentPreservation
    | NonStatutoryReference
    | PendingClassification
    deriving stock (Bounded, Data, Enum, Eq, Generic, Show)


-- | 法令上の保存義務がある区分か（未分類は分からないので偽）。
isStatutory :: PreservationProfile -> Bool
isStatutory = (`notElem` [NonStatutoryReference, PendingClassification])


{- | 取得経路からの判定。拡張子やメディアタイプからは決めない。
電子メール・ウェブ・電子インボイスなどで授受したものは電子取引、紙は書類、スキャンはスキャナ保存。
手入力・外部システム・その他は経路だけでは決められず、利用者の分類を求める。
-}
classify :: AcquisitionMethod -> PreservationProfile
classify = \case
    ElectronicTransaction -> ElectronicTransactionPreservation
    EmailAttachment -> ElectronicTransactionPreservation
    EmailBody -> ElectronicTransactionPreservation
    WebDownload -> ElectronicTransactionPreservation
    EInvoice -> ElectronicTransactionPreservation
    PaperOriginal -> TaxDocumentPreservation
    ScannedPaper -> ScannerPreservation
    ManualImport -> PendingClassification
    ExternalSystemImport -> PendingClassification
    OtherAcquisition _ -> PendingClassification


data ClassificationBasis = DerivedFromAcquisition AcquisitionMethod | ClassifiedByUser Reason
    deriving stock (Data, Eq, Generic, Show)


-- | 判定の記録。利用者の分類の変更は新しい記録として残す。
data Classification = Classification
    { classifiedProfile :: PreservationProfile
    , classificationBasis :: ClassificationBasis
    }
    deriving stock (Data, Eq, Generic, Show)


deriveClassification :: AcquisitionMethod -> Classification
deriveClassification m = Classification (classify m) (DerivedFromAcquisition m)
