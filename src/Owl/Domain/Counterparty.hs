{- | 取引先（Master、設計書 6.23.2）。

'Counterparty' と 'CounterpartyState' の構成子は公開しない。取引先の状態を変えられるのは
'decide' が検証して返した 'CounterpartyEvent' を 'applyEvent' することだけである。
無効化は削除ではなく、過去の記録からの参照は解決できる（MS4）。
-}
module Owl.Domain.Counterparty
    ( CounterpartyId
    , InvoiceRegistrationNumber
    , mkInvoiceRegistrationNumber
    , registrationNumberText
    , CounterpartyRole (..)
    , CounterpartyInput (..)
    , CounterpartyStatus (..)
    , Counterparty
    , counterpartyId
    , counterpartyContent
    , counterpartyStatus
    , isActive
    , CounterpartyState
    , emptyCounterparties
    , findCounterparty
    , findAllCounterparties
    , CounterpartyProblem (..)
    , findCounterpartyProblem
    , CounterpartyCommand (..)
    , CounterpartyEvent (..)
    , CounterpartyError (..)
    , decide
    , applyEvent
    )
where

import Data.Char (isDigit)
import Data.Data (Data)
import Data.Foldable (toList, traverse_)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Maybe (isNothing)
import Data.Text (Text)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Owl.Domain.Shared.Id
import Owl.Domain.Shared.Reason (Reason)
import Owl.Domain.Shared.Validation (Validation, check, failure, toEither)


type CounterpartyId = Id 'KCounterparty


-- | 適格請求書発行事業者の登録番号の形式（MS7）。実在性・有効期間は表さない。
newtype InvoiceRegistrationNumber = InvoiceRegistrationNumber Text
    deriving stock (Data, Eq, Generic, Show)


mkInvoiceRegistrationNumber :: Text -> Maybe InvoiceRegistrationNumber
mkInvoiceRegistrationNumber raw = case T.uncons raw of
    Just ('T', digits) | T.length digits == 13, T.all isDigit digits -> Just (InvoiceRegistrationNumber raw)
    _ -> Nothing


registrationNumberText :: InvoiceRegistrationNumber -> Text
registrationNumberText (InvoiceRegistrationNumber t) = t


data CounterpartyRole = Customer | Supplier | Other
    deriving stock (Bounded, Data, Enum, Eq, Generic, Ord, Show)


-- | 利用者が入力する取引先の内容。
data CounterpartyInput = CounterpartyInput
    { counterpartyName :: Text
    , counterpartyKana :: Maybe Text
    , counterpartyRegistration :: Maybe InvoiceRegistrationNumber
    , counterpartyRoles :: NonEmpty CounterpartyRole
    }
    deriving stock (Data, Eq, Generic, Show)


data CounterpartyStatus = Active | Inactive Reason
    deriving stock (Data, Eq, Generic, Show)


data Counterparty = Counterparty
    { counterpartyId :: CounterpartyId
    , counterpartyContent :: CounterpartyInput
    , counterpartyStatus :: CounterpartyStatus
    }
    deriving stock (Data, Eq, Generic, Show)


newtype CounterpartyState = CounterpartyState (Map CounterpartyId Counterparty)
    deriving stock (Data, Eq, Generic, Show)


-- | 新しい記録から参照できない理由（MS4・J13）。
data CounterpartyProblem = UnknownCounterparty | InactiveCounterparty
    deriving stock (Data, Eq, Generic, Show)


data CounterpartyCommand
    = RegisterCounterparty CounterpartyId CounterpartyInput
    | ChangeCounterparty CounterpartyId CounterpartyInput Reason
    | DeactivateCounterparty CounterpartyId Reason
    | ReactivateCounterparty CounterpartyId Reason
    deriving stock (Data, Eq, Generic, Show)


data CounterpartyEvent
    = CounterpartyRegistered CounterpartyId CounterpartyInput
    | CounterpartyChanged CounterpartyId CounterpartyInput Reason
    | CounterpartyDeactivated CounterpartyId Reason
    | CounterpartyReactivated CounterpartyId Reason
    deriving stock (Data, Eq, Generic, Show)


data CounterpartyError
    = DuplicateCounterpartyId CounterpartyId
    | CounterpartyNotFound CounterpartyId
    | BlankCounterpartyName
    | BlankCounterpartyKana
    | DuplicateCounterpartyRole CounterpartyRole
    | CounterpartyUnchanged CounterpartyId
    | CounterpartyAlreadyInactive CounterpartyId
    | CounterpartyAlreadyActive CounterpartyId
    deriving stock (Data, Eq, Generic, Show)


isActive :: Counterparty -> Bool
isActive = (== Active) . counterpartyStatus


emptyCounterparties :: CounterpartyState
emptyCounterparties = CounterpartyState Map.empty


findCounterparty :: CounterpartyId -> CounterpartyState -> Maybe Counterparty
findCounterparty i (CounterpartyState m) = Map.lookup i m


findAllCounterparties :: CounterpartyState -> [Counterparty]
findAllCounterparties (CounterpartyState m) = Map.elems m


-- | 新しい記録から参照してよいか（MS4・J13）。取消・訂正が元の参照を引き継ぐときは使わない。
findCounterpartyProblem :: CounterpartyId -> CounterpartyState -> Maybe CounterpartyProblem
findCounterpartyProblem i state = case findCounterparty i state of
    Nothing -> Just UnknownCounterparty
    Just c
        | isActive c -> Nothing
        | otherwise -> Just InactiveCounterparty


-- | 入力の自己検証：名称・フリガナは空でなく、区分は重複しない。
validateInput :: CounterpartyInput -> Validation [CounterpartyError] ()
validateInput i =
    check (not (blank (counterpartyName i))) BlankCounterpartyName
        *> check (not (any blank (counterpartyKana i))) BlankCounterpartyKana
        *> traverse_ (failure . pure . DuplicateCounterpartyRole) (duplicates (toList (counterpartyRoles i)))
    where
        blank = T.null . T.strip
        duplicates roles = Map.keys (Map.filter (> (1 :: Int)) (Map.fromListWith (+) [(r, 1) | r <- roles]))


-- | コマンドを検証してイベントを返す。
decide :: CounterpartyCommand -> CounterpartyState -> Either [CounterpartyError] [CounterpartyEvent]
decide command state = case command of
    RegisterCounterparty i content ->
        toEither $
            [CounterpartyRegistered i content]
                <$ ( check (isNothing (findCounterparty i state)) (DuplicateCounterpartyId i)
                        *> validateInput content
                   )
    ChangeCounterparty i content r -> withCounterparty i \c ->
        toEither $
            [CounterpartyChanged i content r]
                <$ ( validateInput content
                        *> check (counterpartyContent c /= content) (CounterpartyUnchanged i)
                   )
    DeactivateCounterparty i r -> withCounterparty i \c ->
        if isActive c then Right [CounterpartyDeactivated i r] else Left [CounterpartyAlreadyInactive i]
    ReactivateCounterparty i r -> withCounterparty i \c ->
        if isActive c then Left [CounterpartyAlreadyActive i] else Right [CounterpartyReactivated i r]
    where
        withCounterparty i k = maybe (Left [CounterpartyNotFound i]) k (findCounterparty i state)


-- | 検証済みのイベントを反映する。検証はしない（設計書 4.3 規則1）。
applyEvent :: CounterpartyState -> CounterpartyEvent -> CounterpartyState
applyEvent (CounterpartyState m) = \case
    CounterpartyRegistered i content -> CounterpartyState (Map.insert i (Counterparty i content Active) m)
    CounterpartyChanged i content _ -> on i \c -> c {counterpartyContent = content}
    CounterpartyDeactivated i r -> on i \c -> c {counterpartyStatus = Inactive r}
    CounterpartyReactivated i _ -> on i \c -> c {counterpartyStatus = Active}
    where
        on i f = CounterpartyState (Map.adjust f i m)
