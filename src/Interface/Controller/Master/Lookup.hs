{- | コントローラー：入力欄の候補とマスタの参照（FR-MST-007）。

科目・取引先・拠点を受ける入力欄では、打った文字から始まる項目を候補として欄のすぐ下に出し、
@Ctrl+Space@ でそのマスタの全部の項目を入力欄の画面の上に重ねて開く。選んだ項目の値を欄に入れる。
-}
module Interface.Controller.Master.Lookup
    ( Lookup (..)
    , LookupKey (..)
    , suggestionLimit
    )
where


-- | 入力欄が受けるマスタ：転記できる科目・集計用の科目（親の科目）・取引先・拠点。
data Lookup = PostableAccounts | SummaryAccounts | Counterparties | Offices
    deriving stock (Bounded, Enum, Eq, Ord, Show)


data LookupKey = PickPrevious | PickNext | PickAccept | PickAcceptNext | PickAcceptPrevious | PickClose
    deriving stock (Bounded, Enum, Eq, Ord, Show)


-- | 欄の下に出す候補の数の上限（全部はマスタを開いて見る）。
suggestionLimit :: Int
suggestionLimit = 8
