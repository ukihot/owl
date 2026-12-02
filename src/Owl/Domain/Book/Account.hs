-- | 勘定科目（設計書 6.1.2）。IFRS の要素を根とする木構造。
--
-- 'Account' と 'Chart' の構成子は公開しない。科目の状態を変えられるのは
-- 'decide' が検証して返した 'AccountEvent' を 'apply' することだけである。
module Owl.Domain.Book.Account
  ( AccountId
  , Element (..)
  , Side (..)
  , AccountCode
  , Account
  , accountId
  , code
  , name
  , element
  , parent
  , postable
  , contra
  , openItem
  , reconcilable
  , status
  , AccountStatus (..)
  , normalSide
  , Chart
  , emptyChart
  , lookupAccount
  , lookupByCode
  , Postability (..)
  , postability
  , NewAccount (..)
  , AccountUsage (..)
  , AccountCommand (..)
  , AccountEvent (..)
  , AccountError (..)
  , decide
  , apply
  ) where

import Data.Foldable (find, traverse_)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Owl.Domain.Shared.Id
import Owl.Domain.Shared.Reason
import Owl.Domain.Shared.Validation

type AccountId = Id 'KAccount

type AccountCode = Text

data Element = Asset | Liability | Equity | Income | Expense
  deriving stock (Eq, Ord, Show, Bounded, Enum)

data Side = Debit | Credit
  deriving stock (Eq, Ord, Show)

data AccountStatus = Active | Inactive Reason
  deriving stock (Eq, Show)

data Account = Account
  { accountId :: AccountId
  , code :: AccountCode
  , name :: Text
  , element :: Element
  , parent :: Maybe AccountId
  , postable :: Bool
  , contra :: Bool
  , openItem :: Bool
  , reconcilable :: Bool
  , status :: AccountStatus
  }
  deriving stock (Eq, Show)

newtype Chart = Chart (Map AccountId Account)
  deriving stock (Eq, Show)

data Postability = Postable | IsAggregate | IsInactive | UnknownAccount
  deriving stock (Eq, Show)

data NewAccount = NewAccount
  { naCode :: Text
  , naName :: Text
  , naParent :: Maybe AccountId
  , naElement :: Maybe Element
  , naPostable :: Bool
  , naContra :: Bool
  , naOpenItem :: Bool
  , naReconcilable :: Bool
  }
  deriving stock (Eq, Show)

-- | 他集約（Ledger, Clearing）から得る科目の利用状況（A6）。
data AccountUsage = AccountUsage {balanceIsZero :: Bool, hasOpenItems :: Bool}
  deriving stock (Eq, Show)

data AccountCommand
  = AddAccount AccountId NewAccount
  | RenameAccount AccountId AccountCode Text Reason
  | MoveAccount AccountId AccountId Reason
  | DeactivateAccount AccountId Reason
  | ReactivateAccount AccountId Reason
  deriving stock (Eq, Show)

data AccountEvent
  = AccountAdded Account
  | AccountRenamed AccountId AccountCode Text Reason
  | AccountMoved AccountId AccountId Reason
  | AccountDeactivated AccountId Reason
  | AccountReactivated AccountId Reason
  deriving stock (Eq, Show)

data AccountError
  = DuplicateAccountId AccountId
  | DuplicateCode AccountCode
  | EmptyCode
  | EmptyName
  | RootExists Element
  | MissingElement
  | ElementOnlyForRoot
  | RootMustBeAggregate
  | ParentNotFound AccountId
  | ParentIsPostable AccountId
  | ParentInactive AccountId
  | FlagRequiresPostable
  | AccountNotFound AccountId
  | CannotMoveRoot
  | ElementMismatch Element Element
  | CycleDetected
  | AlreadyUnderParent
  | NonZeroBalance AccountId
  | OpenItemsRemain AccountId
  | HasActiveChildren AccountId
  | CannotDeactivateRoot
  | AlreadyInactive AccountId
  | AlreadyActive AccountId
  deriving stock (Eq, Show)

normalSide :: Account -> Side
normalSide a
  | contra a = flipSide base
  | otherwise = base
  where
    base = if element a `elem` [Asset, Expense] then Debit else Credit
    flipSide Debit = Credit
    flipSide Credit = Debit

emptyChart :: Chart
emptyChart = Chart Map.empty

lookupAccount :: AccountId -> Chart -> Maybe Account
lookupAccount i (Chart m) = Map.lookup i m

lookupByCode :: AccountCode -> Chart -> Maybe Account
lookupByCode c (Chart m) = find ((== c) . code) (Map.elems m)

-- | 転記先として使えるか（J4, A3）。
postability :: AccountId -> Chart -> Postability
postability i chart = case lookupAccount i chart of
  Nothing -> UnknownAccount
  Just a
    | not (isActive a) -> IsInactive
    | not (postable a) -> IsAggregate
    | otherwise -> Postable

isActive :: Account -> Bool
isActive a = status a == Active

children :: AccountId -> Chart -> [Account]
children i (Chart m) = filter ((== Just i) . parent) (Map.elems m)

-- | i 自身と、その祖先を根まで。
ancestry :: AccountId -> Chart -> [AccountId]
ancestry i chart = i : maybe [] (\a -> maybe [] (`ancestry` chart) (parent a)) (lookupAccount i chart)

codeTakenBy :: Chart -> AccountCode -> Maybe AccountId -> Bool
codeTakenBy chart c self = maybe False ((/= self) . Just . accountId) (lookupByCode c chart)

decide :: (AccountId -> AccountUsage) -> AccountCommand -> Chart -> Either [AccountError] AccountEvent
decide usage cmd chart@(Chart m) = case cmd of
  AddAccount i na ->
    let c = T.strip (naCode na)
        n = T.strip (naName na)
        common =
          check (not (Map.member i m)) (DuplicateAccountId i)
            *> check (not (T.null c)) EmptyCode
            *> check (T.null c || not (codeTakenBy chart c Nothing)) (DuplicateCode c)
            *> check (not (T.null n)) EmptyName
        mk e =
          AccountAdded
            Account
              { accountId = i, code = c, name = n, element = e, parent = naParent na
              , postable = naPostable na, contra = naContra na, openItem = naOpenItem na
              , reconcilable = naReconcilable na, status = Active
              }
     in toEither (mk <$> (common *> placement na))
  RenameAccount i c0 n0 r -> withAccount i $ \_ ->
    let c = T.strip c0
        n = T.strip n0
     in toEither $
          AccountRenamed i c n r
            <$ ( check (not (T.null c)) EmptyCode
                   *> check (T.null c || not (codeTakenBy chart c (Just i))) (DuplicateCode c)
                   *> check (not (T.null n)) EmptyName
               )
  MoveAccount i p r -> withAccount i $ \a -> case parent a of
    Nothing -> Left [CannotMoveRoot]
    Just current -> case lookupAccount p chart of
      Nothing -> Left [ParentNotFound p]
      Just pa ->
        toEither $
          AccountMoved i p r
            <$ ( check (current /= p) AlreadyUnderParent
                   *> check (not (postable pa)) (ParentIsPostable p)
                   *> check (isActive pa) (ParentInactive p)
                   *> check (element pa == element a) (ElementMismatch (element a) (element pa))
                   *> check (i `notElem` ancestry p chart) CycleDetected
               )
  DeactivateAccount i r -> withAccount i $ \a ->
    let u = usage i
     in toEither $
          AccountDeactivated i r
            <$ ( check (parent a /= Nothing) CannotDeactivateRoot
                   *> check (isActive a) (AlreadyInactive i)
                   *> check (balanceIsZero u) (NonZeroBalance i)
                   *> check (not (hasOpenItems u)) (OpenItemsRemain i)
                   *> check (not (any isActive (children i chart))) (HasActiveChildren i)
               )
  ReactivateAccount i r -> withAccount i $ \a ->
    toEither $
      AccountReactivated i r
        <$ ( check (not (isActive a)) (AlreadyActive i)
               *> traverse_ (\p -> check (maybe False isActive (lookupAccount p chart)) (ParentInactive p)) (parent a)
           )
  where
    withAccount i k = maybe (Left [AccountNotFound i]) k (lookupAccount i chart)

    -- 根か子かで要素の決まり方と制約が変わる（A2, A3）。
    placement na = case naParent na of
      Nothing ->
        check (not (naPostable na || naContra na || naOpenItem na || naReconcilable na)) RootMustBeAggregate
          *> case naElement na of
            Nothing -> failure [MissingElement]
            Just e -> e <$ check (not (any (\a -> parent a == Nothing && element a == e) (Map.elems m))) (RootExists e)
      Just p ->
        check (naElement na == Nothing) ElementOnlyForRoot
          *> check (naPostable na || not (naOpenItem na || naReconcilable na)) FlagRequiresPostable
          *> case lookupAccount p chart of
            Nothing -> failure [ParentNotFound p]
            Just pa ->
              element pa
                <$ ( check (not (postable pa)) (ParentIsPostable p)
                       *> check (isActive pa) (ParentInactive p)
                   )

-- | 検証済みのイベントを反映する。検証はしない（設計書 4.3 規則1）。
apply :: Chart -> AccountEvent -> Chart
apply (Chart m) ev = Chart $ case ev of
  AccountAdded a -> Map.insert (accountId a) a m
  AccountRenamed i c n _ -> Map.adjust (\a -> a {code = c, name = n}) i m
  AccountMoved i p _ -> Map.adjust (\a -> a {parent = Just p}) i m
  AccountDeactivated i r -> Map.adjust (\a -> a {status = Inactive r}) i m
  AccountReactivated i _ -> Map.adjust (\a -> a {status = Active}) i m
