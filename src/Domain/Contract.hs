{- | 契約台帳（設計書 6.26, FR-CTR-*）。

家賃・サブスクリプション・保険・借入・リースなど、期間を持ち更新や解約の
期限がある契約そのものを記録する。定期取引（6.24.3、支払いの発生）とは別の
概念で、こちらは「何を・誰と・いつまで・どう更新するか」を持つ。
個人事業者でも法人でも同じ形で使える（事業者の種類に依存しない）。

'Contract' と 'ContractState' の構成子は公開しない。状態を変えられるのは
'decide' が検証して返した 'ContractEvent' を 'applyEvent' することだけである。
-}
module Domain.Contract
    ( ContractId
    , ContractKind (..)
    , BillingCycle (..)
    , cycleMonths
    , PaymentTerms (..)
    , RenewalTerms (..)
    , ContractInput (..)
    , Contract
    , contractId
    , contractContent
    , terminatedOn
    , isActiveOn
    , noticeDeadline
    , paymentDaysBetween
    , ContractState
    , emptyContracts
    , findContract
    , findAllContracts
    , ContractContext (..)
    , ContractCommand (..)
    , ContractEvent (..)
    , ContractError (..)
    , decide
    , applyEvent
    )
where

import Data.Data (Data)
import Data.Map.Strict (Map)
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Time.Calendar (Day, addDays, addGregorianMonthsClip)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Domain.Counterparty (CounterpartyId)
import Domain.Shared.Id
import Domain.Shared.Money (Money (..))
import Domain.Shared.Reason (Reason)
import Domain.Shared.Validation (Validation, check, toEither)


type ContractId = Id 'KContract


-- | 契約の種類。表示と集計のための区分で、会計処理は決めない。
data ContractKind
    = LeaseContract
    | SubscriptionContract
    | InsuranceContract
    | LoanContract
    | ServiceContract
    | OtherContract
    deriving stock (Bounded, Data, Enum, Eq, Generic, Ord, Show)


-- | 支払周期。月数で表す（月払い=1、年払い=12）。
newtype BillingCycle = BillingCycle Int
    deriving stock (Data, Eq, Generic, Ord, Show)


cycleMonths :: BillingCycle -> Int
cycleMonths (BillingCycle n) = n


-- | 定期支払の条件。金額は1回分。
data PaymentTerms = PaymentTerms
    { paymentAmount :: Money
    , paymentCycle :: BillingCycle
    , firstPaymentOn :: Day
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 更新の条件。
data RenewalTerms
    = -- | 期間満了で終了する。
      NoRenewal
    | -- | 利用者が更新手続きをしないと終了する。
      ManualRenewal
    | -- | 解約を申し出ない限り、指定の月数だけ自動で更新される。
      AutoRenewal Int
    deriving stock (Data, Eq, Generic, Show)


-- | 利用者が入力する契約の内容。
data ContractInput = ContractInput
    { contractTitle :: Text
    , contractKind :: ContractKind
    , contractCounterparty :: Maybe CounterpartyId
    , contractStartsOn :: Day
    , contractEndsOn :: Maybe Day
    -- ^ 期間の定めがなければ 'Nothing'。
    , contractRenewal :: RenewalTerms
    , contractNoticeDays :: Int
    -- ^ 解約・更新拒否の申出期限（期間満了日の何日前までか）。0 以上。
    , contractPayment :: Maybe PaymentTerms
    , contractNote :: Maybe Text
    }
    deriving stock (Data, Eq, Generic, Show)


data Contract = Contract
    { contractId :: ContractId
    , contractContent :: ContractInput
    , terminatedOn :: Maybe Day
    }
    deriving stock (Data, Eq, Generic, Show)


newtype ContractState = ContractState (Map ContractId Contract)
    deriving stock (Data, Eq, Generic, Show)


-- | その日に有効か（開始日以降、解約日より前。期間満了日は含む）。
isActiveOn :: Day -> Contract -> Bool
isActiveOn day c =
    contractStartsOn input <= day
        && maybe True (day <=) (contractEndsOn input)
        && maybe True (day <) (terminatedOn c)
    where
        input = contractContent c


{- | 解約・更新拒否の申出期限。期間の定めがなければ 'Nothing'。
申出期限を過ぎると自動更新が確定するため、期限エンジン（6.27）の対象になる。
-}
noticeDeadline :: Contract -> Maybe Day
noticeDeadline c =
    fmap
        (\end -> addDays (negate (toInteger (contractNoticeDays input))) end)
        (contractEndsOn input)
    where
        input = contractContent c


{- | 期間内の支払予定日。初回支払日から周期ごとに生成し、
契約終了日・解約日を過ぎた分は含めない。
-}
paymentDaysBetween :: Day -> Day -> Contract -> [Day]
paymentDaysBetween from until c = case contractPayment input of
    Nothing -> []
    Just terms ->
        takeWhile (<= limit)
            . dropWhile (< from)
            . takeWhile (<= until)
            $ [ addGregorianMonthsClip (toInteger (n * cycleMonths (paymentCycle terms))) (firstPaymentOn terms)
              | n <- [0 ..]
              ]
    where
        input = contractContent c
        limit = minimum (until : maybe [] pure (contractEndsOn input) <> maybe [] (\d -> [addDays (-1) d]) (terminatedOn c))


emptyContracts :: ContractState
emptyContracts = ContractState Map.empty


findContract :: ContractId -> ContractState -> Maybe Contract
findContract i (ContractState m) = Map.lookup i m


findAllContracts :: ContractState -> [Contract]
findAllContracts (ContractState m) = Map.elems m


-- | 他の集約を読む判断に必要な文脈。
data ContractContext = ContractContext
    { counterpartyExists :: CounterpartyId -> Bool
    }


data ContractCommand
    = RegisterContract ContractId ContractInput
    | ChangeContract ContractId ContractInput Reason
    | TerminateContract ContractId Day Reason
    deriving stock (Data, Eq, Generic, Show)


data ContractEvent
    = ContractRegistered ContractId ContractInput
    | ContractChanged ContractId ContractInput Reason
    | ContractTerminated ContractId Day Reason
    deriving stock (Data, Eq, Generic, Show)


data ContractError
    = DuplicateContractId ContractId
    | ContractNotFound ContractId
    | BlankContractTitle
    | ContractCounterpartyNotFound CounterpartyId
    | InvalidContractDates
    | InvalidNoticeDays
    | InvalidRenewalMonths
    | InvalidPaymentTerms
    | ContractAlreadyTerminated ContractId
    deriving stock (Data, Eq, Generic, Show)


validateInput :: ContractContext -> ContractInput -> Validation [ContractError] ()
validateInput context input =
    check (not (T.null (T.strip (contractTitle input)))) BlankContractTitle
        *> check
            (maybe True (contractStartsOn input <=) (contractEndsOn input))
            InvalidContractDates
        *> check (contractNoticeDays input >= 0) InvalidNoticeDays
        *> check renewalOk InvalidRenewalMonths
        *> check paymentOk InvalidPaymentTerms
        *> counterpartyOk
    where
        renewalOk = case contractRenewal input of
            AutoRenewal months -> months > 0
            _ -> True
        paymentOk = case contractPayment input of
            Nothing -> True
            Just terms ->
                cycleMonths (paymentCycle terms) > 0
                    && minor (paymentAmount terms) > 0
                    && contractStartsOn input <= firstPaymentOn terms
        counterpartyOk = case contractCounterparty input of
            Nothing -> check True BlankContractTitle
            Just cp -> check (counterpartyExists context cp) (ContractCounterpartyNotFound cp)


decide :: ContractContext -> ContractCommand -> ContractState -> Either [ContractError] [ContractEvent]
decide context command state = case command of
    RegisterContract i input ->
        toEither $
            [ContractRegistered i input]
                <$ ( check (isNothing (findContract i state)) (DuplicateContractId i)
                        *> validateInput context input
                   )
    ChangeContract i input r -> withContract i \c ->
        toEither $
            [ContractChanged i input r]
                <$ ( validateInput context input
                        *> check (maybe True (contractStartsOn input <) (terminatedOn c)) InvalidContractDates
                   )
    TerminateContract i day r -> withContract i \c ->
        toEither $
            [ContractTerminated i day r]
                <$ ( check (isNothing (terminatedOn c)) (ContractAlreadyTerminated i)
                        *> check (contractStartsOn (contractContent c) <= day) InvalidContractDates
                   )
    where
        withContract i k = maybe (Left [ContractNotFound i]) k (findContract i state)


-- | 検証済みのイベントを反映する。検証はしない（設計書 4.3 規則1）。
applyEvent :: ContractState -> ContractEvent -> ContractState
applyEvent (ContractState m) = \case
    ContractRegistered i input -> ContractState (Map.insert i (Contract i input Nothing) m)
    ContractChanged i input _ -> ContractState (Map.adjust (\c -> c {contractContent = input}) i m)
    ContractTerminated i day _ -> ContractState (Map.adjust (\c -> c {terminatedOn = Just day}) i m)
