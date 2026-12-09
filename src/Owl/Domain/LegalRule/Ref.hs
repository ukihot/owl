{- | 法令の規則の参照（設計書 6.19.1）。判定は使った規則を、識別子・版・確認状態で記録する。

規則の本体（'Owl.Domain.LegalRule'）から分けて置き、規則を参照するだけの集約（証憑の Waiver など）が
規則の本体に依存しないようにする。
-}
module Owl.Domain.LegalRule.Ref
    ( RuleId
    , mkRuleId
    , constantRuleId
    , ruleIdText
    , RuleVersion
    , mkRuleVersion
    , ruleVersionNumber
    , ReviewStatus (..)
    , LegalRuleRef (..)
    )
where

import Data.Char (isAsciiLower, isDigit)
import Data.Data (Data)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import GHC.Generics (Generic)

import Data.Text qualified as T


-- | 規則の識別子（例：@retention.individual.consumption-tax-documents@）。英小文字・数字・@.@・@-@ だけ。
newtype RuleId = RuleId Text
    deriving stock (Data, Eq, Generic, Ord, Show)


mkRuleId :: Text -> Maybe RuleId
mkRuleId t
    | not (T.null t)
    , T.all allowed t
    , not ("." `T.isPrefixOf` t || "." `T.isSuffixOf` t)
    , not (".." `T.isInfixOf` t) =
        Just (RuleId t)
    | otherwise = Nothing
    where
        allowed c = isAsciiLower c || isDigit c || c == '.' || c == '-'


{- | コードに書く規則 ID の定数。形式に合わない文字列は、どの規則にも一致しない ID（空文字列。'mkRuleId' が拒否するので
規則のデータには現れない）になり、判定は規則なしとして要確認になる。
-}
constantRuleId :: Text -> RuleId
constantRuleId t = fromMaybe (RuleId "") (mkRuleId t)


ruleIdText :: RuleId -> Text
ruleIdText (RuleId t) = t


-- | 規則の版（1 から）。改正は新しい版にする。
newtype RuleVersion = RuleVersion Int
    deriving stock (Data, Eq, Generic, Ord, Show)


mkRuleVersion :: Int -> Maybe RuleVersion
mkRuleVersion n
    | n >= 1 = Just (RuleVersion n)
    | otherwise = Nothing


ruleVersionNumber :: RuleVersion -> Int
ruleVersionNumber (RuleVersion n) = n


{- | 規則の確認状態（FR-RUL-003）。規則のデータの確かさであり、利用者の業務の手順ではない。
専門家の確認を待つ状態は持たない（DEC-032）。
-}
data ReviewStatus = Draft | PrimarySourceChecked
    deriving stock (Data, Eq, Generic, Show)


data LegalRuleRef = LegalRuleRef RuleId RuleVersion ReviewStatus
    deriving stock (Data, Eq, Generic, Show)
