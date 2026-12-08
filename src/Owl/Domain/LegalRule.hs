{- | 法令の規則（設計書 6.19, FR-RUL-*）。

保存期間・免除の条件・計算方式の適用条件・経過措置の割合など、法令に基づく判定に使う値と条件を、
版を持つ不変のデータとして持つ。判定の関数は規則を引数で受け取り、規則の値をコードに書かない。
-}
module Owl.Domain.LegalRule
    ( module Owl.Domain.LegalRule.Ref
    , TaxpayerType (..)
    , Applicability (..)
    , anyone
    , Subject (..)
    , EffectivePeriod (..)
    , Condition (..)
    , RuleException (..)
    , EvaluatorVersion (..)
    , RuleValue (..)
    , Source (..)
    , LegalRule (..)
    , ruleRef
    , isEffectiveOn
    , RuleError (..)
    , validateRule
    , RuleSetVersion
    , mkRuleSetVersion
    , ruleSetVersionText
    , RuleSet
    , ruleSetVersion
    , ruleSetRules
    , mkRuleSet
    , RuleGap (..)
    , selectRule
    , LegalRuleState
    , emptyLegalRuleState
    , findRuleSet
    , adoptedRuleSets
    , findAdoptedRule
    , LegalRuleCommand (..)
    , LegalRuleEvent (..)
    , AdoptionError (..)
    , decide
    , applyEvent
    )
where

import Data.Data (Data)
import Data.Foldable (traverse_)
import Data.List (partition, sortOn)
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Owl.Domain.Evidence (AcquisitionMethod, DocumentKind)
import Owl.Domain.LegalRule.Ref
import Owl.Domain.Shared.Money (Money (..))
import Owl.Domain.Shared.Validation


-- | 納税者の種類。
data TaxpayerType = IndividualBusiness | Corporation
    deriving stock (Bounded, Data, Enum, Eq, Generic, Show)


-- | 規則の対象。空のリストは「限定しない」。
data Applicability = Applicability
    { forTaxpayers :: [TaxpayerType]
    , forDocuments :: [DocumentKind]
    , forAcquisitions :: [AcquisitionMethod]
    }
    deriving stock (Data, Eq, Generic, Show)


anyone :: Applicability
anyone = Applicability [] [] []


-- | 規則を当てはめる対象の属性。分からない属性は 'Nothing'（限定のある規則には当てはまらない）。
data Subject = Subject
    { subjectTaxpayer :: Maybe TaxpayerType
    , subjectDocument :: Maybe DocumentKind
    , subjectAcquisition :: Maybe AcquisitionMethod
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 施行日と適用期間（終了日を含む。終了日のないものは改正まで）。
data EffectivePeriod = EffectivePeriod
    { enactedOn :: Day
    , appliesFrom :: Day
    , appliesUntil :: Maybe Day
    }
    deriving stock (Data, Eq, Generic, Show)


newtype Condition = Condition Text
    deriving stock (Data, Eq, Generic, Show)


newtype RuleException = RuleException Text
    deriving stock (Data, Eq, Generic, Show)


-- | 評価に用いる処理の版。
newtype EvaluatorVersion = EvaluatorVersion Int
    deriving stock (Data, Eq, Generic, Ord, Show)


data RuleValue
    = -- | 0 以上 1 以下の割合
      Percentage Rational
    | AmountCap Money
    | -- | 基準期間の売上高の上限など
      Threshold Money
    | Flag Bool
    deriving stock (Data, Eq, Generic, Show)


{- | 出典（FR-RUL-002）。施行日・適用期間・規則の版は規則そのものが持つ。
確認日は一次資料で値を確かめた日（下書きにはない）。
-}
data Source = Source
    { authority :: Text
    , title :: Text
    , url :: Text
    , publishedOn :: Day
    , provision :: Text
    -- ^ 該当する条項
    , verifiedOn :: Maybe Day
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 規則（不変。改正は新しい版）。
data LegalRule = LegalRule
    { ruleId :: RuleId
    , ruleVersion :: RuleVersion
    , appliesTo :: Applicability
    , effective :: EffectivePeriod
    , preconditions :: [Condition]
    , value :: RuleValue
    , exceptions :: [RuleException]
    , evaluator :: EvaluatorVersion
    , source :: Source
    , review :: ReviewStatus
    }
    deriving stock (Data, Eq, Generic, Show)


ruleRef :: LegalRule -> LegalRuleRef
ruleRef r = LegalRuleRef (ruleId r) (ruleVersion r) (review r)


isEffectiveOn :: Day -> LegalRule -> Bool
isEffectiveOn d r = appliesFrom (effective r) <= d && maybe True (d <=) (appliesUntil (effective r))


data RuleError
    = EmptySourceField RuleId RuleVersion Text
    | NotPrimarySource RuleId RuleVersion Text
    | MissingVerification RuleId RuleVersion
    | MissingReviewer RuleId RuleVersion
    | InvalidEffectivePeriod RuleId RuleVersion
    | InvalidRuleValue RuleId RuleVersion
    | DuplicateRuleVersion RuleId RuleVersion
    | EmptyRuleSetVersion
    deriving stock (Data, Eq, Generic, Show)


validateRule :: LegalRule -> [RuleError]
validateRule r =
    [EmptySourceField i v name | (name, field) <- fields, T.null (T.strip (field (source r)))]
        <> [NotPrimarySource i v (url (source r)) | checked, not (isPrimarySource (url (source r)))]
        <> [MissingVerification i v | checked, isNothing (verifiedOn (source r))]
        <> [MissingReviewer i v | ProfessionalReviewed who _ <- [review r], T.null (T.strip who)]
        <> [ InvalidEffectivePeriod i v
           | Just lastDay <- [appliesUntil (effective r)]
           , lastDay < appliesFrom (effective r)
           ]
        <> [InvalidRuleValue i v | not (validValue (value r))]
    where
        i = ruleId r
        v = ruleVersion r
        checked = review r /= Draft
        fields = [("authority", authority), ("title", title), ("url", url), ("provision", provision)]
        validValue = \case
            Percentage p -> 0 <= p && p <= 1
            AmountCap m -> minor m >= 0
            Threshold m -> minor m >= 0
            Flag _ -> True


{- | 一次資料（国税庁・e-Gov 法令検索・財務省）の URL か（FR-RUL-002）。解説記事だけを根拠にしない。
https で、ホスト名が一覧と完全に一致するものだけを認める（利用者情報やよく似た名前を通さない）。
-}
isPrimarySource :: Text -> Bool
isPrimarySource u = case T.stripPrefix "https://" u of
    Just rest -> T.takeWhile (`notElem` ['/', '?', '#']) rest `elem` primaryHosts
    Nothing -> False
    where
        primaryHosts =
            [ "www.nta.go.jp"
            , "nta.go.jp"
            , "elaws.e-gov.go.jp"
            , "laws.e-gov.go.jp"
            , "www.e-gov.go.jp"
            , "www.mof.go.jp"
            , "mof.go.jp"
            ]


-- | 規則の組の版（例：@jp-2027.1@）。
newtype RuleSetVersion = RuleSetVersion Text
    deriving stock (Data, Eq, Generic, Ord, Show)


ruleSetVersionText :: RuleSetVersion -> Text
ruleSetVersionText (RuleSetVersion t) = t


mkRuleSetVersion :: Text -> Maybe RuleSetVersion
mkRuleSetVersion t
    | T.null (T.strip t) = Nothing
    | otherwise = Just (RuleSetVersion (T.strip t))


data RuleSet = RuleSet
    { storedSetVersion :: RuleSetVersion
    , storedRules :: [LegalRule]
    }
    deriving stock (Data, Eq, Generic, Show)


ruleSetVersion :: RuleSet -> RuleSetVersion
ruleSetVersion = storedSetVersion


ruleSetRules :: RuleSet -> [LegalRule]
ruleSetRules = storedRules


mkRuleSet :: RuleSetVersion -> [LegalRule] -> Either [RuleError] RuleSet
mkRuleSet v rs = case concatMap validateRule rs <> duplicates of
    [] -> Right (RuleSet v rs)
    errors -> Left errors
    where
        duplicates =
            [ DuplicateRuleVersion i n
            | ((i, n), count) <-
                Map.toList (Map.fromListWith (+) [((ruleId r, ruleVersion r), 1 :: Int) | r <- rs])
            , count > 1
            ]


-- | 規則を選べない理由。判定は要確認（NeedsReview）になる。
data RuleGap
    = NoRuleFor RuleId Day
    | AmbiguousRules RuleId [RuleVersion]
    | DraftOnly LegalRuleRef
    deriving stock (Data, Eq, Generic, Show)


selectRule :: RuleSet -> RuleId -> Subject -> Day -> Either RuleGap LegalRule
selectRule set i subject d = case (checked, drafts) of
    ([r], _) -> Right r
    ([], []) -> Left (NoRuleFor i d)
    ([], r : _) -> Left (DraftOnly (ruleRef r))
    (many, _) -> Left (AmbiguousRules i (map ruleVersion many))
    where
        (drafts, checked) =
            partition ((== Draft) . review) . sortOn ruleVersion $
                [ r | r <- ruleSetRules set, ruleId r == i, isEffectiveOn d r, appliesToSubject (appliesTo r) subject
                ]


-- | 限定のある対象は、属性が分かっていて一覧に含まれるときだけ当てはまる。
appliesToSubject :: Applicability -> Subject -> Bool
appliesToSubject a s =
    within (forTaxpayers a) (subjectTaxpayer s)
        && within (forDocuments a) (subjectDocument s)
        && within (forAcquisitions a) (subjectAcquisition s)
    where
        within :: Eq x => [x] -> Maybe x -> Bool
        within [] _ = True
        within allowed known = maybe False (`elem` allowed) known


-- | 帳簿が採用した規則の組（写し）。過去の判定は、その判定で使った版で再現する（FR-RUL-005）。
data LegalRuleState = LegalRuleState
    { adoptedSets :: Map.Map RuleSetVersion RuleSet
    , adoptedRules :: Map.Map (RuleId, RuleVersion) LegalRule
    -- ^ 採用した規則の版の索引（組をまたいで、同じ版は同じ内容）
    }
    deriving stock (Data, Eq, Generic, Show)


emptyLegalRuleState :: LegalRuleState
emptyLegalRuleState = LegalRuleState Map.empty Map.empty


findRuleSet :: RuleSetVersion -> LegalRuleState -> Maybe RuleSet
findRuleSet v = Map.lookup v . adoptedSets


adoptedRuleSets :: LegalRuleState -> [RuleSet]
adoptedRuleSets = Map.elems . adoptedSets


findAdoptedRule :: RuleId -> RuleVersion -> LegalRuleState -> Maybe LegalRule
findAdoptedRule i v = Map.lookup (i, v) . adoptedRules


newtype LegalRuleCommand = AdoptRuleSet RuleSet
    deriving stock (Data, Eq, Generic, Show)


newtype LegalRuleEvent = RuleSetAdopted RuleSet
    deriving stock (Data, Eq, Generic, Show)


data AdoptionError
    = RuleSetAlreadyAdopted RuleSetVersion
    | -- | 採用済みの版と内容の違う同じ版（改正は新しい版にする。FR-RUL-004）
      RuleVersionChanged RuleId RuleVersion
    deriving stock (Data, Eq, Generic, Show)


decide :: LegalRuleCommand -> LegalRuleState -> Either [AdoptionError] [LegalRuleEvent]
decide (AdoptRuleSet set) state =
    fmap (: []) . toEither $
        RuleSetAdopted set
            <$ ( check
                    (Map.notMember (ruleSetVersion set) (adoptedSets state))
                    (RuleSetAlreadyAdopted (ruleSetVersion set))
                    *> traverse_ unchanged (ruleSetRules set)
               )
    where
        unchanged r = case findAdoptedRule (ruleId r) (ruleVersion r) state of
            Just earlier | earlier /= r -> failure [RuleVersionChanged (ruleId r) (ruleVersion r)]
            _ -> ok ()


applyEvent :: LegalRuleState -> LegalRuleEvent -> LegalRuleState
applyEvent state (RuleSetAdopted set) =
    LegalRuleState
        { adoptedSets = Map.insert (ruleSetVersion set) set (adoptedSets state)
        , adoptedRules =
            Map.union
                (adoptedRules state)
                (Map.fromList [((ruleId r, ruleVersion r), r) | r <- ruleSetRules set])
        }
