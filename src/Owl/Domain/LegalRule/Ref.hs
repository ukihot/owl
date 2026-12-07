{- | 法令の規則の参照（設計書 6.19.1）。判定は使った規則を、識別子・版・確認状態で記録する。

規則の本体（'Owl.Domain.LegalRule'）から分けて置き、規則を参照するだけの集約（証憑の Waiver など）が
規則の本体に依存しないようにする。
-}
module Owl.Domain.LegalRule.Ref
    ( RuleId
    , mkRuleId
    , ruleIdText
    , RuleVersion
    , mkRuleVersion
    , ruleVersionNumber
    , ReviewStatus (..)
    , isProfessionallyReviewed
    , LegalRuleRef (..)
    )
where

import Data.Char (isAsciiLower, isDigit)
import Data.Data (Data)
import Data.Text (Text)
import Data.Time.Calendar (Day)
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


{- | 規則の確認状態（FR-RUL-003）。一次資料の確認と専門家のレビューは別の状態である。
'ProfessionalReviewed' は実在の専門家のレビューを記録した場合に限る（AI のレビューや開発者の判断では付けない）。
-}
data ReviewStatus
    = Draft
    | PrimarySourceChecked
    | -- | レビューした者と日
      ProfessionalReviewed Text Day
    deriving stock (Data, Eq, Generic, Show)


isProfessionallyReviewed :: ReviewStatus -> Bool
isProfessionallyReviewed = \case
    ProfessionalReviewed _ _ -> True
    _ -> False


data LegalRuleRef = LegalRuleRef RuleId RuleVersion ReviewStatus
    deriving stock (Data, Eq, Generic, Show)
