{- | 勘定科目（設計書 6.1.2）と、その子エンティティの補助科目（6.1.3）。IFRS の要素を根とする木構造。

'Account'・'Subaccount'・'ChartState' の構成子は公開しない。科目と補助科目の状態を変えられるのは
'decide' が検証して返した 'AccountEvent' を 'applyEvent' することだけである。
補助科目は親の勘定科目を経由してだけ作成・変更・無効化する（A8）。
-}
module Domain.Book.Account
    ( AccountId
    , AccountType (..)
    , Side (..)
    , opposite
    , AccountCode
    , Account
    , accountId
    , code
    , name
    , accountType
    , parent
    , postable
    , contra
    , openItem
    , reconcilable
    , status
    , AccountStatus (..)
    , subaccountsOf
    , subaccountRequirement
    , axisRequirements
    , requirementFor
    , SubaccountId
    , Subaccount
    , subaccountId
    , subaccountCode
    , subaccountName
    , subaccountStatus
    , SubaccountRequirement (..)
    , findSubaccount
    , deriveNormalSide
    , ChartState
    , emptyChart
    , findAccount
    , findAccountByCode
    , findAllAccounts
    , PostabilityStatus (..)
    , derivePostability
    , NewAccount (..)
    , AccountUsage (..)
    , AccountCommand (..)
    , AccountEvent (..)
    , AccountError (..)
    , decide
    , applyEvent
    )
where

import Data.Data (Data)
import Data.Foldable (find, traverse_)
import Data.Map.Strict (Map)
import Data.Text (Text)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Domain.Management.Tags (Axis, AxisRequirement (..))
import Domain.Shared.Id
import Domain.Shared.Reason
import Domain.Shared.Validation


type AccountId = Id 'KAccount


type AccountCode = Text


data AccountType = Asset | Liability | Equity | Income | Expense
    deriving stock (Bounded, Data, Enum, Eq, Generic, Ord, Show)


-- | 借方・貸方。識別子を持たず値そのものに意味がある値オブジェクト。
data Side = Debit | Credit
    deriving stock (Data, Eq, Generic, Ord, Show)


opposite :: Side -> Side
opposite Debit = Credit
opposite Credit = Debit


data AccountStatus = Active | Inactive Reason
    deriving stock (Data, Eq, Generic, Show)


data Account = Account {
    accountId :: AccountId
    , code :: AccountCode
    , name :: Text
    , accountType :: AccountType
    , parent :: Maybe AccountId
    , postable :: Bool
    , contra :: Bool
    , openItem :: Bool
    , reconcilable :: Bool
    , status :: AccountStatus
    , subaccountsOf :: Map SubaccountId Subaccount
    , subaccountRequirement :: SubaccountRequirement
    , axisRequirements :: Map Axis AxisRequirement
    -- ^ 分析軸の割当の要否（6.24.1、MG2）。無い軸は 'AxisOptional'
    }
    deriving stock (Data, Eq, Generic, Show)


type SubaccountId = Id 'KSubaccount


-- | 補助科目。コードは親の勘定科目の中で一意（A8）。
data Subaccount = Subaccount {
    subaccountId :: SubaccountId
    , subaccountCode :: AccountCode
    , subaccountName :: Text
    , subaccountStatus :: AccountStatus
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 転記で補助科目の指定を求めるか（A9）。
data SubaccountRequirement = Optional | Required
    deriving stock (Data, Eq, Generic, Show)


newtype ChartState = ChartState (Map AccountId Account)
    deriving stock (Data, Eq, Generic, Show)


data PostabilityStatus = Postable | IsAggregate | IsInactive | UnknownAccount
    deriving stock (Data, Eq, Generic, Show)


data NewAccount = NewAccount {
    naCode :: Text
    , naName :: Text
    , naParent :: Maybe AccountId
    , naAccountType :: Maybe AccountType
    , naPostable :: Bool
    , naContra :: Bool
    , naOpenItem :: Bool
    , naReconcilable :: Bool
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 他集約（LedgerState, Clearing）から得る科目の利用状況（A6）。
data AccountUsage = AccountUsage {balanceIsZero :: Bool, hasOpenItems :: Bool}
    deriving stock (Data, Eq, Generic, Show)


data AccountCommand
    = AddAccount AccountId NewAccount
    | RenameAccount AccountId AccountCode Text Reason
    | MoveAccount AccountId AccountId Reason
    | DeactivateAccount AccountId Reason
    | ReactivateAccount AccountId Reason
    | AddSubaccount AccountId SubaccountId AccountCode Text
    | ChangeSubaccount AccountId SubaccountId AccountCode Text Reason
    | DeactivateSubaccount AccountId SubaccountId Reason
    | ReactivateSubaccount AccountId SubaccountId Reason
    | SetSubaccountRequirement AccountId SubaccountRequirement Reason
    | SetAxisRequirement AccountId Axis AxisRequirement Reason
    deriving stock (Data, Eq, Generic, Show)


data AccountEvent
    = AccountAdded Account
    | AccountRenamed AccountId AccountCode Text Reason
    | AccountMoved AccountId AccountId Reason
    | AccountDeactivated AccountId Reason
    | AccountReactivated AccountId Reason
    | SubaccountAdded AccountId Subaccount
    | SubaccountChanged AccountId SubaccountId AccountCode Text Reason
    | SubaccountDeactivated AccountId SubaccountId Reason
    | SubaccountReactivated AccountId SubaccountId Reason
    | SubaccountRequirementChanged AccountId SubaccountRequirement Reason
    | AxisRequirementSet AccountId Axis AxisRequirement Reason
    deriving stock (Data, Eq, Generic, Show)


data AccountError
    = DuplicateAccountId AccountId
    | DuplicateCode AccountCode
    | EmptyCode
    | EmptyName
    | RootExists AccountType
    | MissingAccountType
    | AccountTypeOnlyForRoot
    | RootMustBeAggregate
    | ParentNotFound AccountId
    | ParentIsPostable AccountId
    | ParentInactive AccountId
    | FlagRequiresPostable
    | AccountNotFound AccountId
    | CannotMoveRoot
    | AccountTypeMismatch AccountType AccountType
    | CycleDetected
    | AlreadyUnderParent
    | NonZeroBalance AccountId
    | OpenItemsRemain AccountId
    | HasActiveChildren AccountId
    | CannotDeactivateRoot
    | AlreadyInactive AccountId
    | AlreadyActive AccountId
    | AccountInactive AccountId
    | DuplicateSubaccountId SubaccountId
    | DuplicateSubaccountCode AccountId AccountCode
    | EmptySubaccountCode
    | EmptySubaccountName
    | SubaccountOnAggregate AccountId
    | SubaccountNotFound AccountId SubaccountId
    | SubaccountAlreadyInactive SubaccountId
    | SubaccountAlreadyActive SubaccountId
    | RequiredWithoutSubaccounts AccountId
    | SubaccountRequirementUnchanged AccountId
    | AxisRequirementUnchanged AccountId Axis
    deriving stock (Data, Eq, Generic, Show)


deriveNormalSide :: Account -> Side
deriveNormalSide a
    | contra a = opposite base
    | otherwise = base
    where
        base = if accountType a `elem` [Asset, Expense] then Debit else Credit


-- | その軸の割当の要否（MG2）。設定がなければ任意。
requirementFor :: Axis -> Account -> AxisRequirement
requirementFor axis account = Map.findWithDefault AxisOptional axis (axisRequirements account)


emptyChart :: ChartState
emptyChart = ChartState Map.empty


findAccount :: AccountId -> ChartState -> Maybe Account
findAccount i (ChartState m) = Map.lookup i m


findAllAccounts :: ChartState -> [Account]
findAllAccounts (ChartState m) = Map.elems m


-- | 親の勘定科目の下の補助科目。親が違えば見つからない。
findSubaccount :: AccountId -> SubaccountId -> ChartState -> Maybe Subaccount
findSubaccount a s chart = findAccount a chart >>= Map.lookup s . subaccountsOf


findAccountByCode :: AccountCode -> ChartState -> Maybe Account
findAccountByCode c (ChartState m) = find ((== c) . code) (Map.elems m)


-- | 転記先として使えるか（J4, A3）。
derivePostability :: AccountId -> ChartState -> PostabilityStatus
derivePostability i chart = case findAccount i chart of
    Nothing -> UnknownAccount
    Just a
        | not (isActive a) -> IsInactive
        | not (postable a) -> IsAggregate
        | otherwise -> Postable


isActive :: Account -> Bool
isActive a = status a == Active


findChildren :: AccountId -> ChartState -> [Account]
findChildren i (ChartState m) = filter ((== Just i) . parent) (Map.elems m)


-- | i 自身と、その祖先を根まで。
deriveAncestry :: AccountId -> ChartState -> [AccountId]
deriveAncestry i chart = i : maybe [] (\a -> maybe [] (`deriveAncestry` chart) (parent a)) (findAccount i chart)


isCodeTaken :: ChartState -> AccountCode -> Maybe AccountId -> Bool
isCodeTaken chart c self = maybe False ((/= self) . Just . accountId) (findAccountByCode c chart)


decide
    :: (AccountId -> AccountUsage) -> AccountCommand -> ChartState -> Either [AccountError] AccountEvent
decide usage cmd chart@(ChartState m) = case cmd of
    AddAccount i na ->
        let
            c = T.strip (naCode na)
            n = T.strip (naName na)
            common =
                check (not (Map.member i m)) (DuplicateAccountId i)
                    *> check (not (T.null c)) EmptyCode
                    *> check (T.null c || not (isCodeTaken chart c Nothing)) (DuplicateCode c)
                    *> check (not (T.null n)) EmptyName
            mk e =
                AccountAdded
                    Account {
                        accountId = i
                        , code = c
                        , name = n
                        , accountType = e
                        , parent = naParent na
                        , postable = naPostable na
                        , contra = naContra na
                        , openItem = naOpenItem na
                        , reconcilable = naReconcilable na
                        , status = Active
                        , subaccountsOf = Map.empty
                        , subaccountRequirement = Optional
                        , axisRequirements = Map.empty
                        }
        in
            toEither (mk <$> (common *> placement na))
    RenameAccount i c0 n0 r -> withAccount i $ \_ ->
        let
            c = T.strip c0
            n = T.strip n0
        in
            toEither $
                AccountRenamed i c n r
                    <$ ( check (not (T.null c)) EmptyCode
                            *> check (T.null c || not (isCodeTaken chart c (Just i))) (DuplicateCode c)
                            *> check (not (T.null n)) EmptyName
                       )
    MoveAccount i p r -> withAccount i $ \a -> case parent a of
        Nothing -> Left [CannotMoveRoot]
        Just current -> case findAccount p chart of
            Nothing -> Left [ParentNotFound p]
            Just pa ->
                toEither $
                    AccountMoved i p r
                        <$ ( check (current /= p) AlreadyUnderParent
                                *> check (not (postable pa)) (ParentIsPostable p)
                                *> check (isActive pa) (ParentInactive p)
                                *> check (accountType pa == accountType a) (AccountTypeMismatch (accountType a) (accountType pa))
                                *> check (i `notElem` deriveAncestry p chart) CycleDetected
                           )
    DeactivateAccount i r -> withAccount i $ \a ->
        let
            u = usage i
        in
            toEither $
                AccountDeactivated i r
                    <$ ( check (parent a /= Nothing) CannotDeactivateRoot
                            *> check (isActive a) (AlreadyInactive i)
                            *> check (balanceIsZero u) (NonZeroBalance i)
                            *> check (not (hasOpenItems u)) (OpenItemsRemain i)
                            *> check (not (any isActive (findChildren i chart))) (HasActiveChildren i)
                       )
    ReactivateAccount i r -> withAccount i $ \a ->
        toEither $
            AccountReactivated i r
                <$ ( check (not (isActive a)) (AlreadyActive i)
                        *> traverse_ (\p -> check (maybe False isActive (findAccount p chart)) (ParentInactive p)) (parent a)
                   )
    AddSubaccount a s c0 n0 -> withAccount a \account ->
        let
            c = T.strip c0
            n = T.strip n0
        in
            toEither $
                SubaccountAdded a (Subaccount s c n Active)
                    -- ponytail: 補助科目 ID の重複は全科目を走査する。追加は稀なので索引は持たない。
                    <$ ( check (not (any (Map.member s . subaccountsOf) (Map.elems m))) (DuplicateSubaccountId s)
                            *> validateSubaccountNames account a c n Nothing
                            *> check (postable account) (SubaccountOnAggregate a)
                            *> check (isActive account) (AccountInactive a)
                       )
    ChangeSubaccount a s c0 n0 r -> withSubaccount a s \account _ ->
        let
            c = T.strip c0
            n = T.strip n0
        in
            toEither (SubaccountChanged a s c n r <$ validateSubaccountNames account a c n (Just s))
    DeactivateSubaccount a s r -> withSubaccount a s \account sub ->
        toEither $
            SubaccountDeactivated a s r
                <$ ( check (subaccountStatus sub == Active) (SubaccountAlreadyInactive s)
                        *> check
                            (subaccountRequirement account == Optional || hasActiveSubaccount account (Just s))
                            (RequiredWithoutSubaccounts a)
                   )
    ReactivateSubaccount a s r -> withSubaccount a s \_ sub ->
        toEither
            (SubaccountReactivated a s r <$ check (subaccountStatus sub /= Active) (SubaccountAlreadyActive s))
    SetAxisRequirement a axis requirement r -> withAccount a \account ->
        toEither $
            AxisRequirementSet a axis requirement r
                <$ check (requirementFor axis account /= requirement) (AxisRequirementUnchanged a axis)
    SetSubaccountRequirement a requirement r -> withAccount a \account ->
        toEither $
            SubaccountRequirementChanged a requirement r
                <$ ( check (subaccountRequirement account /= requirement) (SubaccountRequirementUnchanged a)
                        *> check
                            (requirement == Optional || hasActiveSubaccount account Nothing)
                            (RequiredWithoutSubaccounts a)
                   )
    where
        withAccount i k = maybe (Left [AccountNotFound i]) k (findAccount i chart)
        withSubaccount a s k =
            withAccount a \account -> maybe (Left [SubaccountNotFound a s]) (k account) (Map.lookup s (subaccountsOf account))

        -- 根か子かで要素の決まり方と制約が変わる（A2, A3）。
        placement na = case naParent na of
            Nothing ->
                check (not (naPostable na || naContra na || naOpenItem na || naReconcilable na)) RootMustBeAggregate
                    *> case naAccountType na of
                        Nothing -> failure [MissingAccountType]
                        Just e ->
                            e
                                <$ check (not (any (\a -> parent a == Nothing && accountType a == e) (Map.elems m))) (RootExists e)
            Just p ->
                check (naAccountType na == Nothing) AccountTypeOnlyForRoot
                    *> check (naPostable na || not (naOpenItem na || naReconcilable na)) FlagRequiresPostable
                    *> case findAccount p chart of
                        Nothing -> failure [ParentNotFound p]
                        Just pa ->
                            accountType pa
                                <$ ( check (not (postable pa)) (ParentIsPostable p)
                                        *> check (isActive pa) (ParentInactive p)
                                   )


-- | 検証済みのイベントを反映する。検証はしない（設計書 4.3 規則1）。
applyEvent :: ChartState -> AccountEvent -> ChartState
applyEvent (ChartState m) ev = ChartState $ case ev of
    AccountAdded a -> Map.insert (accountId a) a m
    AccountRenamed i c n _ -> Map.adjust (\a -> a {code = c, name = n}) i m
    AccountMoved i p _ -> Map.adjust (\a -> a {parent = Just p}) i m
    AccountDeactivated i r -> Map.adjust (\a -> a {status = Inactive r}) i m
    AccountReactivated i _ -> Map.adjust (\a -> a {status = Active}) i m
    SubaccountAdded a sub -> Map.adjust (\x -> x {subaccountsOf = Map.insert (subaccountId sub) sub (subaccountsOf x)}) a m
    SubaccountChanged a s c n _ -> adjustSubaccount a s (\x -> x {subaccountCode = c, subaccountName = n}) m
    SubaccountDeactivated a s r -> adjustSubaccount a s (\x -> x {subaccountStatus = Inactive r}) m
    SubaccountReactivated a s _ -> adjustSubaccount a s (\x -> x {subaccountStatus = Active}) m
    SubaccountRequirementChanged a requirement _ -> Map.adjust (\x -> x {subaccountRequirement = requirement}) a m
    AxisRequirementSet a axis requirement _ -> Map.adjust (\x -> x {axisRequirements = Map.insert axis requirement (axisRequirements x)}) a m


adjustSubaccount
    :: AccountId
    -> SubaccountId
    -> (Subaccount -> Subaccount)
    -> Map AccountId Account
    -> Map AccountId Account
adjustSubaccount a s f = Map.adjust (\x -> x {subaccountsOf = Map.adjust f s (subaccountsOf x)}) a


-- | 補助科目のコードと名称（A8：コードは親の勘定科目の中で、無効化したものも含めて一意）。
validateSubaccountNames
    :: Account -> AccountId -> AccountCode -> Text -> Maybe SubaccountId -> Validation [AccountError] ()
validateSubaccountNames account a c n self =
    check (not (T.null c)) EmptySubaccountCode
        *> check (T.null c || not taken) (DuplicateSubaccountCode a c)
        *> check (not (T.null n)) EmptySubaccountName
    where
        taken = any (\x -> subaccountCode x == c && Just (subaccountId x) /= self) (subaccountsOf account)


-- | 有効な補助科目があるか（@except@ を除いて）。
hasActiveSubaccount :: Account -> Maybe SubaccountId -> Bool
hasActiveSubaccount account except =
    any (\x -> subaccountStatus x == Active && Just (subaccountId x) /= except) (subaccountsOf account)
