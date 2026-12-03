-- | 検証結果（設計書 5.6, 第 7 章, DEC-014）。
module Owl.Domain.Shared.Check
    ( CheckStatus (..)
    , CheckId
    , Finding (..)
    , CheckResult
    , checkId
    , checkStatus
    , checkFindings
    , mkCheckResult
    , notChecked
    , notApplicable
    , isBlocking
    , requiresAcknowledgement
    )
where

import Data.Data (Data)
import Data.Text (Text)
import GHC.Generics (Generic)

import Owl.Domain.Shared.Ref (EntityRef)


data CheckStatus = Passed | Info | Warning | Error | NotChecked | NotApplicable
    deriving stock (Bounded, Data, Enum, Eq, Generic, Ord, Show)


type CheckId = Text


-- | 該当事項。対象の記録を指す。文言は持たない（設計書 5.7）。
newtype Finding = Finding [EntityRef]
    deriving stock (Data, Eq, Generic, Show)


data CheckResult = CheckResult
    { checkId :: CheckId
    , checkStatus :: CheckStatus
    , checkFindings :: [Finding]
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 該当事項があれば検証項目の重大度、なければ Passed。
mkCheckResult :: CheckId -> CheckStatus -> [Finding] -> CheckResult
mkCheckResult i severity findings = CheckResult i (if null findings then Passed else severity) findings


-- | 検証を実行していない（Passed と区別する。AC-048）。
notChecked :: CheckId -> CheckResult
notChecked i = CheckResult i NotChecked []


-- | 検証対象が存在しない。
notApplicable :: CheckId -> CheckResult
notApplicable i = CheckResult i NotApplicable []


-- | 締めを阻害するか。
isBlocking :: CheckStatus -> Bool
isBlocking = (== Error)


-- | 締めに理由付きの承認が必要か。
requiresAcknowledgement :: CheckStatus -> Bool
requiresAcknowledgement s = s == Warning || s == NotChecked
