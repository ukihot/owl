-- | 識別子（設計書 5.2）。UUIDv7 を幽霊型で種別ごとに区別する。
module Domain.Shared.Id
    ( Kind (..)
    , Id (..)
    , LineId (..)
    , PolicyId
    , mkPolicyId
    , PolicyRef (..)
    , displayPolicyRef
    , defaultPolicyId
    , HasPrefix (..)
    , displayId
    , parseId
    )
where

import Data.Data (Data)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.UUID.Types (UUID)
import GHC.Generics (Generic)

import Data.Text qualified as T
import Data.UUID.Types qualified as UUID


data Kind
    = KEvidence
    | KArtifact
    | KImport
    | KObservation
    | KFact
    | KAssessment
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
    | KOffice
    | KSubaccount
    | KCounterparty
    | KJournalTemplate
    | KTaxpayer
    | KTaxAssessment
    | KObligation
    | KPreservationRecord
    | KCompliance
    | KStorage
    | KLocation
    | KVerification
    | KOrganization
    | KPeer
    | KActor
    | KSession
    | KInvitation
    | KContract
    | KRegistrationCheck
    | KDimension
    | KDimensionValue
    | KDepartment
    | KRecurring
    | KSandbox
    | KBudget
    | KAllocation


newtype Id (k :: Kind) = Id UUID
    deriving stock (Data, Eq, Generic, Ord, Show)


-- | 仕訳明細の安定した参照（FR-JNL-012）。仕訳 ID と明細番号。確定後は変わらない。
data LineId = LineId (Id 'KJournal) Int
    deriving stock (Data, Eq, Generic, Ord, Show)


newtype PolicyId = PolicyId Text
    deriving stock (Data, Eq, Generic, Ord, Show)


mkPolicyId :: Text -> Maybe PolicyId
mkPolicyId raw
    | all validPart (T.splitOn "-" raw) = Just (PolicyId raw)
    | otherwise = Nothing
    where
        validPart part = not (T.null part) && T.all (\c -> ('a' <= c && c <= 'z') || ('0' <= c && c <= '9')) part


data PolicyRef = PolicyRef PolicyId Integer
    deriving stock (Data, Eq, Generic, Ord, Show)


displayPolicyRef :: PolicyRef -> Text
displayPolicyRef (PolicyRef (PolicyId slug) version) = slug <> "@" <> T.show version


defaultPolicyId :: PolicyId
defaultPolicyId = PolicyId "owl-jp-ifrs-oriented"


class HasPrefix (k :: Kind) where
    prefix :: Proxy k -> Text


instance HasPrefix 'KEvidence where prefix _ = "EVD"


instance HasPrefix 'KImport where prefix _ = "IMP"


instance HasPrefix 'KObservation where prefix _ = "OBS"


instance HasPrefix 'KFact where prefix _ = "EVT"


instance HasPrefix 'KAssessment where prefix _ = "ASM"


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


instance HasPrefix 'KArtifact where prefix _ = "ART"


instance HasPrefix 'KOffice where prefix _ = "OFF"


instance HasPrefix 'KSubaccount where prefix _ = "SUB"


instance HasPrefix 'KCounterparty where prefix _ = "CP"


instance HasPrefix 'KJournalTemplate where prefix _ = "TPL"


instance HasPrefix 'KContract where prefix _ = "CTR"


instance HasPrefix 'KTaxpayer where prefix _ = "TXP"


instance HasPrefix 'KTaxAssessment where prefix _ = "TAX"


instance HasPrefix 'KObligation where prefix _ = "OBL"


instance HasPrefix 'KPreservationRecord where prefix _ = "PRS"


instance HasPrefix 'KCompliance where prefix _ = "CMP"


instance HasPrefix 'KStorage where prefix _ = "STG"


instance HasPrefix 'KLocation where prefix _ = "LOC"


instance HasPrefix 'KPeer where prefix _ = "PEER"


instance HasPrefix 'KOrganization where prefix _ = "ORG"


instance HasPrefix 'KInvitation where prefix _ = "INV"


instance HasPrefix 'KVerification where prefix _ = "VRF"


instance HasPrefix 'KActor where prefix _ = "ACT"


instance HasPrefix 'KSession where prefix _ = "SES"


instance HasPrefix 'KDimension where prefix _ = "DIM"


instance HasPrefix 'KDimensionValue where prefix _ = "DMV"


instance HasPrefix 'KDepartment where prefix _ = "DEP"


instance HasPrefix 'KBudget where prefix _ = "BDG"


instance HasPrefix 'KAllocation where prefix _ = "ALC"


instance HasPrefix 'KRecurring where prefix _ = "RCR"


instance HasPrefix 'KSandbox where prefix _ = "SBX"


-- | 表示形式：接頭辞と UUID 末尾 8 桁（乱数部）。
displayId :: forall k. HasPrefix k => Id k -> Text
displayId (Id u) = prefix (Proxy @k) <> "-" <> T.takeEnd 8 (UUID.toText u)


-- | 正規形の UUID のみ受け付ける。ファイル名に使うためパス走査も防ぐ（NFR-SEC-004）。
parseId :: Text -> Maybe (Id k)
parseId = fmap Id . UUID.fromText
