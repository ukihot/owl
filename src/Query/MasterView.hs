{- | 読み取りモデル：マスタの一覧（設計書 11.7・6.23、FR-MST-002、FR-MST-006）。

科目表は会計要素別に、親の下に子を一段深くしてコード順に並べ、補助科目は勘定科目の下に置く。
拠点は開設日順、取引先は読み（なければ名称）順。今の状態の一覧で、過去の時点の問いには答えない。
-}
module Query.MasterView
    ( ChartSection (..)
    , ChartRow (..)
    , ChartRowKind (..)
    , chartView
    , suggestAccounts
    , suggestParents
    , suggestCounterparties
    , suggestOffices
    , OfficeRow (..)
    , officeView
    , CounterpartyRow (..)
    , counterpartyView
    , TemplateLineRow (..)
    , JournalTemplateRow (..)
    , journalTemplateView
    , suggestJournalTemplates
    )
where

import Data.Foldable (toList)
import Data.List (sortOn)
import Data.Maybe (fromMaybe, isNothing)
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import Domain.Book.Account
    ( Account
    , AccountCode
    , AccountStatus (..)
    , AccountType
    , ChartState
    , Side
    , SubaccountRequirement
    )
import Domain.Master.Counterparty (CounterpartyId, CounterpartyRole, CounterpartyState)
import Domain.Master.JournalTemplate (JournalTemplateId, JournalTemplateState)
import Domain.Master.Office (OfficeId, OfficeState)
import Domain.Shared.Id (displayId)
import Domain.Shared.Money (minor, toMoney)

import Domain.Book.Account qualified as Account
import Domain.Master.Counterparty qualified as Counterparty
import Domain.Master.JournalTemplate qualified as JournalTemplate
import Domain.Master.Office qualified as Office


data ChartSection = ChartSection {
    sectionElement :: AccountType
    , sectionRows :: [ChartRow]
    }
    deriving stock (Eq, Show)


data ChartRow = ChartRow {
    chartDepth :: Int
    , chartCode :: AccountCode
    , chartName :: Text
    , chartKind :: ChartRowKind
    , chartActive :: Bool
    , chartOwner :: Maybe AccountCode
    -- ^ 補助科目の行のとき、属する勘定科目のコード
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
                    : map
                        (subaccountRow (depth + 1) (Account.code a))
                        (sortOn Account.subaccountCode (toList (Account.subaccountsOf a)))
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
                Nothing
        subaccountRow depth owner sub =
            ChartRow
                depth
                (Account.subaccountCode sub)
                (Account.subaccountName sub)
                SubaccountRow
                (Account.subaccountStatus sub == Active)
                (Just owner)


data OfficeRow = OfficeRow {
    officeRowId :: OfficeId
    , officeRowName :: Text
    , officeOpenedOn :: Day
    , officeClosedOn :: Maybe Day
    , officePrimary :: Bool
    , officeRowPostal :: Maybe Text
    , officeRowAddress :: Text
    -- ^ 所在地の最初の行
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
                (Office.postalCode (Office.officeAddress (Office.officeContent o)))
                (NonEmpty.head (Office.addressLines (Office.officeAddress (Office.officeContent o))))


data CounterpartyRow = CounterpartyRow {
    counterpartyRowId :: CounterpartyId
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


{- | 入力欄の候補（FR-MST-007）：転記できる使用中の科目のうち、コードか名称が @typed@ で始まるもの。
科目表と同じ順（会計要素別・親子・コード順）。@typed@ が空なら全部。補助科目と集計用の科目は出さない。
-}
suggestAccounts :: Text -> ChartState -> [ChartRow]
suggestAccounts typed =
    filter (\r -> postable r && chartActive r && startsWith typed [chartCode r, chartName r])
        . chartRows
    where
        postable r = case chartKind r of
            PostableAccount _ -> True
            _ -> False


-- | 親の科目の候補：使用中の集計用の科目。
suggestParents :: Text -> ChartState -> [ChartRow]
suggestParents typed =
    filter
        (\r -> chartKind r == SummaryAccount && chartActive r && startsWith typed [chartCode r, chartName r])
        . chartRows


-- | 取引先の候補：使用中の取引先のうち、名称か読みが @typed@ で始まるもの（読み順）。
suggestCounterparties :: Text -> CounterpartyState -> [CounterpartyRow]
suggestCounterparties typed =
    filter
        ( \c ->
            counterpartyRowActive c && startsWith typed (counterpartyRowName c : toList (counterpartyRowKana c))
        )
        . counterpartyView


-- | 拠点の候補：閉鎖していない拠点のうち、名称が @typed@ で始まるもの。
suggestOffices :: Text -> OfficeState -> [OfficeRow]
suggestOffices typed = filter (\o -> isNothing (officeClosedOn o) && startsWith typed [officeRowName o]) . officeView


chartRows :: ChartState -> [ChartRow]
chartRows = concatMap sectionRows . chartView


-- | どれかが @typed@ で始まる（英字の大小は区別しない）。
startsWith :: Text -> [Text] -> Bool
startsWith typed = any ((T.toCaseFold typed `T.isPrefixOf`) . T.toCaseFold)


-- | 辞書の明細の型。科目・補助科目はコードで、取引先は識別子で示す（表示形式はプレゼンターが決める）。
data TemplateLineRow = TemplateLineRow {
    templateLineAccountCode :: AccountCode
    , templateLineAccountName :: Text
    , templateLineSubaccountCode :: Maybe AccountCode
    , templateLineCounterparty :: Maybe CounterpartyId
    , templateLineSide :: Side
    , templateLineAmount :: Maybe Integer
    }
    deriving stock (Eq, Show)


data JournalTemplateRow = JournalTemplateRow {
    journalTemplateRowId :: JournalTemplateId
    , journalTemplateRowName :: Text
    , journalTemplateRowSearchTerms :: [Text]
    , journalTemplateRowDescription :: Text
    , journalTemplateRowLines :: [TemplateLineRow]
    , journalTemplateRowActive :: Bool
    }
    deriving stock (Eq, Show)


-- | 仕訳辞書の一覧（名称順）。明細の科目名は今の科目表から引く。
journalTemplateView :: ChartState -> JournalTemplateState -> [JournalTemplateRow]
journalTemplateView chart =
    map toRow
        . sortOn (JournalTemplate.jtName . JournalTemplate.journalTemplateContent)
        . JournalTemplate.findAllJournalTemplates
    where
        toRow template =
            JournalTemplateRow
                (JournalTemplate.journalTemplateId template)
                (JournalTemplate.jtName content)
                (JournalTemplate.jtSearchTerms content)
                (JournalTemplate.jtDescription content)
                (map lineRow (toList (JournalTemplate.jtLines content)))
                (JournalTemplate.isActive template)
            where
                content = JournalTemplate.journalTemplateContent template
        lineRow line =
            TemplateLineRow
                (maybe (displayId (JournalTemplate.tlAccount line)) Account.code account)
                (maybe mempty Account.name account)
                ( Account.subaccountCode
                    <$> ( JournalTemplate.tlSubaccount line
                            >>= \sub -> Account.findSubaccount (JournalTemplate.tlAccount line) sub chart
                        )
                )
                (JournalTemplate.tlCounterparty line)
                (JournalTemplate.tlSide line)
                (minor . toMoney <$> JournalTemplate.tlAmount line)
            where
                account = Account.findAccount (JournalTemplate.tlAccount line) chart


{- | 入力欄の候補（FR-MST-007）：使用中の仕訳辞書のうち、名称か検索語が @typed@ で始まるもの（名称順）。
@typed@ が空なら使用中の全部。
-}
suggestJournalTemplates :: Text -> ChartState -> JournalTemplateState -> [JournalTemplateRow]
suggestJournalTemplates typed chart =
    filter
        ( \row ->
            journalTemplateRowActive row
                && startsWith typed (journalTemplateRowName row : journalTemplateRowSearchTerms row)
        )
        . journalTemplateView chart
