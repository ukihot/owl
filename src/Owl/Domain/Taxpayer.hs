{- | 納税者（設計書 6.18, FR-TXP-*）。

納税者は、法令上の保存義務と納税義務を負う主体である。帳簿・端末・利用者とは別の概念で、帳簿に一つ登録する。
属性（申告の種類・消費税の課税状態・インボイスの登録・会計期間・適用する規則の版など）は課税期間ごとの履歴として持ち、
訂正は新しい記録として前の記録を残す（TP2）。照会は課税期間（または日付）を必ず引数に取り、
現在の属性を過去の課税期間に当てはめる経路を作らない（TP3）。

'Taxpayer' と 'TaxpayerState' の構成子は公開しない。状態を変えられるのは 'decide' が返したイベントの反映だけである。
-}
module Owl.Domain.Taxpayer
    ( module Owl.Domain.Taxpayer.Profile
    , module Owl.Domain.Taxpayer.Method
    , TaxpayerId
    , Jurisdiction (..)
    , TaxpayerInput (..)
    , Taxpayer
    , taxpayerId
    , taxpayerContent
    , findProfile
    , findProfileOn
    , profileHistory
    , methodHistory
    , TaxpayerState
    , emptyTaxpayers
    , findTaxpayer
    , TaxpayerContext (..)
    , TaxpayerCommand (..)
    , TaxpayerEvent (..)
    , TaxpayerError (..)
    , decide
    , applyEvent
    )
where

import Data.Data (Data)
import Data.Foldable (find, toList, traverse_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Owl.Domain.LegalRule (RuleSet, RuleSetVersion, TaxpayerType (..))
import Owl.Domain.Period.FiscalYear (FiscalYearId)
import Owl.Domain.Shared.DateRange (containsDay)
import Owl.Domain.Shared.Id
import Owl.Domain.Shared.Reason (Reason)
import Owl.Domain.Shared.Validation (Validation, check, failure, ok, toEither)
import Owl.Domain.Taxpayer.Method
import Owl.Domain.Taxpayer.Profile


type TaxpayerId = Id 'KTaxpayer


-- | 税法の管轄。初期は日本だけ。
data Jurisdiction = JP
    deriving stock (Bounded, Data, Enum, Eq, Generic, Show)


data TaxpayerInput = TaxpayerInput
    { legalName :: Text
    , businessName :: Maybe Text
    , jurisdiction :: Jurisdiction
    }
    deriving stock (Data, Eq, Generic, Show)


data Taxpayer = Taxpayer
    { storedTaxpayerId :: TaxpayerId
    , storedContent :: TaxpayerInput
    , storedProfiles :: Map TaxPeriodId (NonEmpty ProfileRecord)
    -- ^ 新しい記録が先頭
    , storedMethods :: Map TaxPeriodId (NonEmpty TaxPeriodMethod)
    -- ^ 新しい記録が先頭
    }
    deriving stock (Data, Eq, Generic, Show)


taxpayerId :: Taxpayer -> TaxpayerId
taxpayerId = storedTaxpayerId


taxpayerContent :: Taxpayer -> TaxpayerInput
taxpayerContent = storedContent


-- | 課税期間の現在の属性（訂正後のもの）。
findProfile :: TaxPeriodId -> Taxpayer -> Maybe PeriodProfile
findProfile i = fmap (recordedProfile . NonEmpty.head) . Map.lookup i . storedProfiles


-- | 日付を含む課税期間の現在の属性。
findProfileOn :: Day -> Taxpayer -> Maybe PeriodProfile
findProfileOn d t =
    find (\p -> containsDay (profileRange p) d) (currentProfiles t)


-- | 各課税期間の現在の属性。
currentProfiles :: Taxpayer -> [PeriodProfile]
currentProfiles = map (recordedProfile . NonEmpty.head) . Map.elems . storedProfiles


-- | 課税期間の属性の履歴（新しい記録が先頭）。
profileHistory :: TaxPeriodId -> Taxpayer -> [ProfileRecord]
profileHistory i = maybe [] toList . Map.lookup i . storedProfiles


-- | 課税期間の計算方式の履歴（新しい記録が先頭）。
methodHistory :: TaxPeriodId -> Taxpayer -> [TaxPeriodMethod]
methodHistory i = maybe [] toList . Map.lookup i . storedMethods


newtype TaxpayerState = TaxpayerState (Maybe Taxpayer)
    deriving stock (Data, Eq, Generic, Show)


emptyTaxpayers :: TaxpayerState
emptyTaxpayers = TaxpayerState Nothing


findTaxpayer :: TaxpayerState -> Maybe Taxpayer
findTaxpayer (TaxpayerState t) = t


-- * コマンド


-- | 他の集約を読む判断に必要な文脈。
data TaxpayerContext = TaxpayerContext
    { fiscalYearExists :: FiscalYearId -> Bool
    , adoptedRuleSet :: RuleSetVersion -> Maybe RuleSet
    , evidenceExists :: Id 'KEvidence -> Bool
    }


data TaxpayerCommand
    = RegisterTaxpayer TaxpayerId TaxpayerInput
    | RecordPeriodProfile PeriodProfile
    | CorrectPeriodProfile PeriodProfile Reason
    | SelectConsumptionTaxMethod TaxPeriodId MethodSelection
    deriving stock (Data, Eq, Generic, Show)


data TaxpayerEvent
    = TaxpayerRegistered TaxpayerId TaxpayerInput
    | PeriodProfileRecorded PeriodProfile
    | PeriodProfileCorrected PeriodProfile Reason
    | ConsumptionTaxMethodSelected TaxPeriodMethod
    deriving stock (Data, Eq, Generic, Show)


data TaxpayerError
    = TaxpayerAlreadyRegistered TaxpayerId
    | TaxpayerNotRegistered
    | BlankLegalName
    | BlankBusinessName
    | DuplicateTaxPeriod TaxPeriodId
    | TaxPeriodNotFound TaxPeriodId
    | -- | 課税期間の属性の期間が重なる（TP1）
      OverlappingTaxPeriod TaxPeriodId
    | IndividualPeriodNotCalendarYear TaxPeriodId
    | ExtensionForIndividual TaxPeriodId
    | NegativeExtension TaxPeriodId
    | InvalidBaseAmount TaxPeriodId
    | FiscalYearNotFound FiscalYearId
    | RuleSetNotAdopted RuleSetVersion
    | ElectionEvidenceNotFound (Id 'KEvidence)
    | ProfileUnchanged TaxPeriodId
    deriving stock (Data, Eq, Generic, Show)


decide
    :: TaxpayerContext -> TaxpayerCommand -> TaxpayerState -> Either [TaxpayerError] [TaxpayerEvent]
decide context command (TaxpayerState current) = case command of
    RegisterTaxpayer i input -> case current of
        Just t -> Left [TaxpayerAlreadyRegistered (taxpayerId t)]
        Nothing ->
            toEither $
                [TaxpayerRegistered i input]
                    <$ ( check (not (blank (legalName input))) BlankLegalName
                            *> check (not (any blank (businessName input))) BlankBusinessName
                       )
    RecordPeriodProfile p -> withTaxpayer \t ->
        toEither $
            [PeriodProfileRecorded p]
                <$ ( check (isNothing (findProfile (profilePeriod p) t)) (DuplicateTaxPeriod (profilePeriod p))
                        *> validateProfile context t p
                   )
    CorrectPeriodProfile p r -> withTaxpayer \t -> case findProfile (profilePeriod p) t of
        Nothing -> Left [TaxPeriodNotFound (profilePeriod p)]
        Just earlier ->
            toEither $
                [PeriodProfileCorrected p r]
                    <$ ( check (earlier /= p) (ProfileUnchanged (profilePeriod p))
                            *> validateProfile context t p
                       )
    SelectConsumptionTaxMethod i selection -> withTaxpayer \t -> case findProfile i t of
        Nothing -> Left [TaxPeriodNotFound i]
        Just p -> case adoptedRuleSet context (profileRules p) of
            Nothing -> Left [RuleSetNotAdopted (profileRules p)]
            Just set ->
                toEither $
                    [ ConsumptionTaxMethodSelected
                        ( TaxPeriodMethod
                            i
                            selection
                            (assessMethod set p (selectionAnswers selection) (selectedMethod selection))
                            (profileRules p)
                        )
                    ]
                        <$ traverse_
                            (\e -> check (evidenceExists context e) (ElectionEvidenceNotFound e))
                            (selectionElection selection)
    where
        withTaxpayer k = maybe (Left [TaxpayerNotRegistered]) k current
        blank = T.null . T.strip


-- | 属性の自己検証と、他の課税期間・会計年度・規則の組との整合（TP1）。
validateProfile :: TaxpayerContext -> Taxpayer -> PeriodProfile -> Validation [TaxpayerError] ()
validateProfile context t p =
    traverse_ overlapping others
        *> check (isCalendarYearPeriod p) (IndividualPeriodNotCalendarYear i)
        *> check (profileFilingExtension p >= 0) (NegativeExtension i)
        *> check
            (profileTaxpayerType p == Corporation || profileFilingExtension p == 0)
            (ExtensionForIndividual i)
        *> check (hasValidBaseAmounts p) (InvalidBaseAmount i)
        *> check (fiscalYearExists context (profileFiscalYear p)) (FiscalYearNotFound (profileFiscalYear p))
        *> check (isJust (adoptedRuleSet context (profileRules p))) (RuleSetNotAdopted (profileRules p))
    where
        i = profilePeriod p
        others = [other | other <- currentProfiles t, profilePeriod other /= i]
        overlapping other
            | overlapsProfile other p = failure [OverlappingTaxPeriod (profilePeriod other)]
            | otherwise = ok ()


applyEvent :: TaxpayerState -> TaxpayerEvent -> TaxpayerState
applyEvent (TaxpayerState current) = \case
    TaxpayerRegistered i input -> TaxpayerState (Just (Taxpayer i input Map.empty Map.empty))
    PeriodProfileRecorded p -> on \t ->
        t {storedProfiles = Map.insert (profilePeriod p) (ProfileRecord p Nothing :| []) (storedProfiles t)}
    PeriodProfileCorrected p r ->
        on \t ->
            t
                { storedProfiles =
                    Map.adjust (NonEmpty.cons (ProfileRecord p (Just r))) (profilePeriod p) (storedProfiles t)
                }
    ConsumptionTaxMethodSelected m ->
        on \t ->
            t
                { storedMethods =
                    Map.insertWith (<>) (methodPeriod m) (m :| []) (storedMethods t)
                }
    where
        on f = TaxpayerState (fmap f current)
