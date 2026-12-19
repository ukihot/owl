{- | 入力欄で使う語（言語によらない）と、入力欄の初期値。

画面の言語を変えても、入力する語は変わらない（記録の手順を言語に依存させない）。
-}
module Interface.Catalog.Token
    ( yesNoTokens
    , approvalTokens
    , defaultPeerListen
    , factKindTokens
    , treatmentTokens
    , entityKindTokens
    , roleTokens
    , sideTokens
    , templateLineSeparator
    , templateFieldSeparator
    , amountAssignmentSeparator
    , spaceSeparator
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
    , hyphen
    , digitSeparator
    )
where

import Data.Text (Text)

import Data.Text qualified as T

import Domain.Book.Account (Side (..))
import Domain.Book.Settings (EntityKind (..))
import Domain.Fact (FactKind (..))
import Domain.Master.Counterparty (CounterpartyRole (..))
import Domain.Policy (Treatment (..))


-- | 「はい」と読めない答えを同意として扱わない（J10 の明示的な要求など）。
yesNoTokens :: [(Text, Bool)]
yesNoTokens = [("yes", True), ("no", False)]


-- | 端末の参加を承認する答え。これ以外は承認しない。
approvalTokens :: [Text]
approvalTokens = ["y", "yes"]


-- | 端末の招待で待ち受ける既定のアドレス。
defaultPeerListen :: Text
defaultPeerListen = "0.0.0.0:4433"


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


-- | 仕訳辞書の明細の貸借（FR-MST-005）。
sideTokens :: [(Text, Side)]
sideTokens = [("dr", Debit), ("cr", Credit)]


-- | 仕訳辞書の明細を一つの欄に並べるときの区切り。
templateLineSeparator :: Char
templateLineSeparator = ';'


-- | 仕訳辞書の明細の中で、科目・補助科目・貸借・金額・取引先を分ける区切り。
templateFieldSeparator :: Char
templateFieldSeparator = ':'


-- | 展開のときに明細番号と金額を結ぶ区切り（@2=5000@）。
amountAssignmentSeparator :: Char
amountAssignmentSeparator = '='


-- | 区切りの後に置く空白。
spaceSeparator :: Text
spaceSeparator = " "


-- | 一つの欄に複数の語を書くときの区切り。
listSeparator :: Char
listSeparator = ','


-- | UUID の区切り（末尾の省略形を比べるときに除く）。
hyphen :: Text
hyphen = "-"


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
