{- | 読み取りモデル：マスタの一覧（設計書 11.7・6.23、FR-MST-002、FR-MST-006）。

科目表は会計要素別に、親の下に子を一段深くしてコード順に並べ、補助科目は勘定科目の下に置く。
部署は開設日順、取引先は読み（なければ名称）順。今の状態の一覧で、過去の時点の問いには答えない。
-}
module Owl.Query.MasterView
    ( ChartSection (..)
    , ChartRow (..)
    , ChartRowKind (..)
    , chartView
    , OfficeRow (..)
    , officeView
    , CounterpartyRow (..)
    , counterpartyView
    )
where

import Data.Foldable (toList)
import Data.List (sortOn)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Owl.Domain.Book.Account
    ( Account
    , AccountCode
    , AccountStatus (..)
    , AccountType
    , ChartState
    , SubaccountRequirement
    )
import Owl.Domain.Counterparty (CounterpartyId, CounterpartyRole, CounterpartyState)
import Owl.Domain.Office (OfficeId, OfficeState)

import Owl.Domain.Book.Account qualified as Account
import Owl.Domain.Counterparty qualified as Counterparty
import Owl.Domain.Office qualified as Office


data ChartSection = ChartSection
    { sectionElement :: AccountType
    , sectionRows :: [ChartRow]
    }
    deriving stock (Eq, Show)


data ChartRow = ChartRow
    { chartDepth :: Int
    , chartCode :: AccountCode
    , chartName :: Text
    , chartKind :: ChartRowKind
    , chartActive :: Bool
    }
    deriving stock (Eq, Show)


-- | 集計用の科目・転記できる科目（補助科目の指定）・補助科目。
data ChartRowKind
    = SummaryAccount
    | PostableAccount SubaccountRequirement
    | SubaccountRow
    deriving stock (Eq, Show)


chartView :: ChartState -> [ChartSection]
chartView chart = [ChartSection e (concatMap (tree Set.empty 0) (roots e)) | e <- [minBound .. maxBound]]
    where
        accounts = Account.findAllAccounts chart
        known = Set.fromList (map Account.accountId accounts)
        children =
            Map.fromListWith (<>) [(p, [a]) | a <- accounts, Just p <- [Account.parent a], Set.member p known]
        -- 親がない（または科目表にない）科目が、その会計要素の根
        roots e =
            byCode
                [ a | a <- accounts, Account.accountType a == e, maybe True (`Set.notMember` known) (Account.parent a)
                ]
        byCode = sortOn Account.code
        -- 親子の循環があっても止まるよう、辿った科目は二度辿らない
        tree :: Set.Set Account.AccountId -> Int -> Account -> [ChartRow]
        tree seen depth a
            | Set.member (Account.accountId a) seen = []
            | otherwise =
                accountRow depth a
                    : map (subaccountRow (depth + 1)) (sortOn Account.subaccountCode (toList (Account.subaccountsOf a)))
                        <> concatMap
                            (tree (Set.insert (Account.accountId a) seen) (depth + 1))
                            (byCode (fromMaybe [] (Map.lookup (Account.accountId a) children)))
        accountRow depth a =
            ChartRow
                depth
                (Account.code a)
                (Account.name a)
                (if Account.postable a then PostableAccount (Account.subaccountRequirement a) else SummaryAccount)
                (Account.status a == Active)
        subaccountRow depth sub =
            ChartRow
                depth
                (Account.subaccountCode sub)
                (Account.subaccountName sub)
                SubaccountRow
                (Account.subaccountStatus sub == Active)


data OfficeRow = OfficeRow
    { officeRowId :: OfficeId
    , officeRowName :: Text
    , officeOpenedOn :: Day
    , officeClosedOn :: Maybe Day
    , officePrimary :: Bool
    }
    deriving stock (Eq, Show)


officeView :: OfficeState -> [OfficeRow]
officeView =
    map toRow
        . sortOn
            (\o -> (Office.openedOn (Office.officeContent o), Office.officeName (Office.officeContent o)))
        . Office.findAllOffices
    where
        toRow o =
            OfficeRow
                (Office.officeId o)
                (Office.officeName (Office.officeContent o))
                (Office.openedOn (Office.officeContent o))
                (Office.closedOn o)
                (Office.isPrimary o)


data CounterpartyRow = CounterpartyRow
    { counterpartyRowId :: CounterpartyId
    , counterpartyRowName :: Text
    , counterpartyRowKana :: Maybe Text
    , counterpartyRowRegistration :: Maybe Text
    , counterpartyRowRoles :: [CounterpartyRole]
    , counterpartyRowActive :: Bool
    }
    deriving stock (Eq, Show)


counterpartyView :: CounterpartyState -> [CounterpartyRow]
counterpartyView = map toRow . sortOn sortKey . Counterparty.findAllCounterparties
    where
        content = Counterparty.counterpartyContent
        sortKey c = fromMaybe (Counterparty.counterpartyName (content c)) (Counterparty.counterpartyKana (content c))
        toRow c =
            CounterpartyRow
                (Counterparty.counterpartyId c)
                (Counterparty.counterpartyName (content c))
                (Counterparty.counterpartyKana (content c))
                (Counterparty.registrationNumberText <$> Counterparty.counterpartyRegistration (content c))
                (toList (Counterparty.counterpartyRoles (content c)))
                (Counterparty.isActive c)
