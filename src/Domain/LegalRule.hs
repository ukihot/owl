{- | 法令の規則（設計書 6.19, FR-RUL-*）。

保存期間・免除の条件・計算方式の適用条件・経過措置の割合など、法令に基づく判定に使う値と条件を、
版を持つ不変のデータとして持つ。判定の関数は規則を引数で受け取り、規則の値をコードに書かない。
-}
module Domain.LegalRule
    ( module Domain.LegalRule.Ref
    , TaxpayerType (..)
    , Applicability (..)
    , anyone
    , Subject (..)
    , EffectivePeriod (..)
    , Condition (..)
    , RuleException (..)
    , EvaluatorVersion (..)
    , RuleValue (..)
    , StartRule (..)
    , PeriodBasis (..)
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
    , selectRuleOverlapping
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
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import Data.Time.Calendar (Day, fromGregorianValid)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Domain.Evidence (AcquisitionMethod, DocumentKind)
import Domain.LegalRule.Ref
import Domain.Shared.Money (Money (..))
import Domain.Shared.Validation


-- | 納税者の種類。
data TaxpayerType = IndividualBusiness | Corporation
    deriving stock (Bounded, Data, Enum, Eq, Generic, Show)


-- | 規則の対象。空のリストは「限定しない」。
data Applicability = Applicability {
    forTaxpayers :: [TaxpayerType]
    , forDocuments :: [DocumentKind]
    , forAcquisitions :: [AcquisitionMethod]
    }
    deriving stock (Data, Eq, Generic, Show)


anyone :: Applicability
anyone = Applicability [] [] []


-- | 規則を当てはめる対象の属性。分からない属性は 'Nothing'（限定のある規則には当てはまらない）。
data Subject = Subject {
    subjectTaxpayer :: Maybe TaxpayerType
    , subjectDocument :: Maybe DocumentKind
    , subjectAcquisition :: Maybe AcquisitionMethod
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 施行日と適用期間（終了日を含む。終了日のないものは改正まで）。
data EffectivePeriod = EffectivePeriod {
    enactedOn :: Day
    , appliesFrom :: Day
    , appliesUntil :: Maybe Day
    }
    deriving stock (Data, Eq, Generic, Show)


newtype Condition = Condition Text
    deriving stock (Data, Eq, Generic, Ord, Show)


newtype RuleException = RuleException Text
    deriving stock (Data, Eq, Generic, Show)


-- | 評価に用いる処理の版。
newtype EvaluatorVersion = EvaluatorVersion Int
    deriving stock (Data, Eq, Generic, Ord, Show)


data RuleValue
    = -- | 起算日の規則と年数（1 以上）。保存期間（FR-RET-001）
      RetentionPeriod StartRule Int
    | -- | 0 以上 1 以下の割合
      Percentage Rational
    | AmountCap Money
    | -- | 基準期間の売上高の上限など
      Threshold Money
    | -- | 解像度（dpi）・階調など、金額でない下限（1 以上）
      MinimumCount Int
    | Flag Bool
    deriving stock (Data, Eq, Generic, Show)


{- | 保存期間の起算日の規則（設計書 6.20.5）。登録日からは数えない（FR-RET-001）。

* 'DayAfterInNextYear' m d：基準日（帳簿の閉鎖の日・書類の作成又は受領の日）の属する年の翌年 m 月 d 日の翌日
* 'MonthsAfterPeriodEnd' b n e：基準日の属する期間（b）の末日の翌日から n 月を経過した日。
  e が真なら、確定申告書の提出期限の延長の月数を n に加える
-}
data StartRule
    = DayAfterInNextYear Int Int
    | MonthsAfterPeriodEnd PeriodBasis Int Bool
    deriving stock (Data, Eq, Generic, Show)


-- | 'MonthsAfterPeriodEnd' が数える期間。
data PeriodBasis = BusinessYear | ConsumptionTaxPeriod
    deriving stock (Bounded, Data, Enum, Eq, Generic, Show)


{- | 出典（FR-RUL-002）。施行日・適用期間・規則の版は規則そのものが持つ。
確認日は一次資料で値を確かめた日（下書きにはない）。
-}
data Source = Source {
    authority :: Text
    , title :: Text
    , url :: Text
    , publishedOn :: Day
    , provision :: Text
    -- ^ 該当する条項
    , verifiedOn :: Maybe Day
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 規則（不変。改正は新しい版）。
data LegalRule = LegalRule {
    ruleId :: RuleId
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
            RetentionPeriod start years -> years >= 1 && validStart start
            Percentage p -> 0 <= p && p <= 1
            AmountCap m -> minor m >= 0
            Threshold m -> minor m >= 0
            MinimumCount n -> n >= 1
            Flag _ -> True
        validStart = \case
            DayAfterInNextYear m d -> isJust (fromGregorianValid 2001 m d)
            MonthsAfterPeriodEnd _ n _ -> n >= 0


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


data RuleSet = RuleSet {
    storedSetVersion :: RuleSetVersion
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


{- | 期間と適用期間が重なる版を選ぶ（「令和 5 年 10 月 1 日から令和 8 年 9 月 30 日までの日の属する課税期間」のような規則）。
選び方は 'selectRule' と同じ（確認済みの版を優先し、重なりや下書きだけの場合は 'RuleGap'）。
-}
selectRuleOverlapping :: RuleSet -> RuleId -> Subject -> Day -> Day -> Either RuleGap LegalRule
selectRuleOverlapping set i subject from to = case (checked, drafts) of
    ([r], _) -> Right r
    ([], []) -> Left (NoRuleFor i from)
    ([], r : _) -> Left (DraftOnly (ruleRef r))
    (many, _) -> Left (AmbiguousRules i (map ruleVersion many))
    where
        (drafts, checked) =
            partition ((== Draft) . review) . sortOn ruleVersion $
                [ r
                | r <- ruleSetRules set
                , ruleId r == i
                , appliesFrom (effective r) <= to
                , maybe True (from <=) (appliesUntil (effective r))
                , appliesToSubject (appliesTo r) subject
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
data LegalRuleState = LegalRuleState {
    adoptedSets :: Map.Map RuleSetVersion RuleSet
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
    LegalRuleState {
        adoptedSets = Map.insert (ruleSetVersion set) set (adoptedSets state)
        , adoptedRules =
            Map.union
                (adoptedRules state)
                (Map.fromList [((ruleId r, ruleVersion r), r) | r <- ruleSetRules set])
        }
