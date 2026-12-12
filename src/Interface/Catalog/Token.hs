{- | 入力欄で使う語（言語によらない）と、入力欄の初期値。

画面の言語を変えても、入力する語は変わらない（記録の手順を言語に依存させない）。
-}
module Interface.Catalog.Token
    ( yesNoTokens
    , factKindTokens
    , treatmentTokens
    , entityKindTokens
    , roleTokens
    , defaultRoles
    , defaultFactKind
    , defaultTreatment
    , defaultEntityKind
    , defaultCurrency
    , defaultActorName
    , defaultTimeZone
    , defaultPost
    , defaultCancelClearings
    , tokenOf
    , tokensOf
    , listSeparator
    , digitSeparator
    )
where

import Data.Text (Text)

import Data.Text qualified as T

import Domain.Book.Settings (EntityKind (..))
import Domain.Counterparty (CounterpartyRole (..))
import Domain.Fact (FactKind (..))
import Domain.Policy (Treatment (..))


-- | 「はい」と読めない答えを同意として扱わない（J10 の明示的な要求など）。
yesNoTokens :: [(Text, Bool)]
yesNoTokens = [("yes", True), ("no", False)]


factKindTokens :: [(Text, FactKind)]
factKindTokens =
    [ ("sale", Sale)
    , ("purchase", Purchase)
    , ("receipt", Receipt)
    , ("payment", Payment)
    , ("resource-acquisition", ResourceAcquisition)
    , ("resource-disposal", ResourceDisposal)
    , ("borrowing", Borrowing)
    , ("repayment", Repayment)
    , ("transfer", Transfer)
    , ("capital-contribution", CapitalContribution)
    , ("owner-contribution", OwnerContribution)
    , ("owner-drawing", OwnerDrawing)
    , ("return", Return)
    , ("refund", Refund)
    ]


treatmentTokens :: [(Text, Treatment)]
treatmentTokens =
    [ ("expense", Expense)
    , ("capitalize-ppe", CapitalizePPE)
    , ("recognize-payable", RecognizePayable)
    , ("recognize-receivable", RecognizeReceivable)
    , ("recognize-revenue", RecognizeRevenue)
    , ("settle-open-item", SettleOpenItem)
    , ("transfer-funds", TransferFunds)
    , ("owner-equity", OwnerEquity)
    , ("borrow", Borrow)
    , ("repay", Repay)
    , ("no-entry", NoEntry)
    , ("depreciate", Depreciate)
    , ("dispose", Dispose)
    ]


entityKindTokens :: [(Text, EntityKind)]
entityKindTokens = [("sole-proprietor", SoleProprietor), ("corporation", Corporation), ("individual", Individual)]


-- | 取引先の区分（FR-MST-004。複数のときは 'listSeparator' で区切る）。
roleTokens :: [(Text, CounterpartyRole)]
roleTokens = [("customer", Customer), ("supplier", Supplier), ("other", Other)]


defaultRoles :: [CounterpartyRole]
defaultRoles = [Supplier]


-- | 一つの欄に複数の語を書くときの区切り。
listSeparator :: Char
listSeparator = ','


-- | 複数の値の語（'listSeparator' と空白で区切る）。
tokensOf :: Eq a => [(Text, a)] -> [a] -> Text
tokensOf table = T.intercalate (T.pack [listSeparator, ' ']) . map (tokenOf table)


-- | 表の中の値の語。表になければ空。
tokenOf :: Eq a => [(Text, a)] -> a -> Text
tokenOf table value = maybe mempty fst (lookupValue table)
    where
        lookupValue = foldr (\entry rest -> if snd entry == value then Just entry else rest) Nothing


defaultFactKind :: FactKind
defaultFactKind = Purchase


defaultTreatment :: Treatment
defaultTreatment = Expense


defaultEntityKind :: EntityKind
defaultEntityKind = SoleProprietor


defaultCurrency :: Text
defaultCurrency = "JPY"


-- | 行為者名が環境から取れないときの既定値（言語によらない）。
defaultActorName :: Text
defaultActorName = "owner"


defaultTimeZone :: Text
defaultTimeZone = "Asia/Tokyo"


-- | 記録した仕訳はその場で確定する。
defaultPost :: Bool
defaultPost = True


-- | 消込は明示しない限り取り消さない（J10）。
defaultCancelClearings :: Bool
defaultCancelClearings = False


-- | 金額の桁区切り（入力でも表示でも同じ）。
digitSeparator :: Char
digitSeparator = ','
