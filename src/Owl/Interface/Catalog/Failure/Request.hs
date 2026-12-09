{- | 文言：入力をドメインの値に詰め替えられない（11.5, UX-012）。ドメインには届いていない。

利用者が打った語（科目のコード・短縮 ID）はそのまま示す。取引先名は示さず、候補の短縮 ID だけを示す（NFR-SEC-007）。
-}
module Owl.Interface.Catalog.Failure.Request
    ( requestExplanation
    )
where

import Data.Text (Text)

import Data.Text qualified as T

import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Interface.Catalog.Failure (Explanation (..))
import Owl.Interface.Catalog.Language (Language (..))


requestExplanation :: Language -> RequestError -> Explanation
requestExplanation lang e = Explanation (codeOf e) what why fix
    where
        (what, why, fix) = textOf lang e


codeOf :: RequestError -> Text
codeOf = \case
    UnknownAccountCode _ -> "E-JNL-003"
    UnknownSubaccountCode _ _ -> "E-ACC-006"
    UnknownReference _ -> "E-SHR-003"
    AmbiguousReference _ _ -> "E-SHR-002"
    WrongReferenceKind _ -> "E-SHR-004"
    MalformedReference _ -> "E-SHR-005"
    TooShortReference _ -> "E-SHR-006"
    EmptyReason _ -> "E-EVT-002"
    NonPositiveAmount _ -> "E-SHR-007"
    UnsupportedCurrencyCode _ -> "E-SHR-001"
    InvalidContentHash _ -> "E-SHR-008"
    InvalidDateRange _ _ -> "E-SHR-009"
    InvalidRegistrationNumber _ -> "E-MST-005"
    AmbiguousCounterpartyName _ _ -> "E-MST-006"


textOf :: Language -> RequestError -> (Text, Text, Text)
textOf = \case
    English -> \case
        UnknownAccountCode c ->
            ( "There is no account with code " <> c <> "."
            , "Accounts are entered by their code in the chart."
            , "Check the code in the chart of accounts."
            )
        UnknownSubaccountCode a s ->
            ( "Account " <> a <> " has no sub-account " <> s <> "."
            , "A sub-account is entered by its code under its own account."
            , "Check the account's sub-accounts."
            )
        UnknownReference r ->
            ( "Nothing in this book has the ID " <> r <> "."
            , "Records are referred to by their ID."
            , "Check the ID in the list."
            )
        AmbiguousReference r cs ->
            ( "The ID " <> r <> " matches several records: " <> T.intercalate ", " cs <> "."
            , "A short ID must point to exactly one record."
            , "Type more characters of the ID."
            )
        WrongReferenceKind r ->
            ( "The ID " <> r <> " is not the kind of record asked for here."
            , "Each field takes one kind of record."
            , "Check the ID's prefix (for example JE- for a journal entry)."
            )
        MalformedReference r ->
            ( "The ID " <> r <> " is not in a readable form."
            , "An ID is a prefix and hexadecimal digits."
            , "Copy the ID from the list."
            )
        TooShortReference r ->
            ( "The ID " <> r <> " is too short."
            , "A short ID needs enough digits to be checked."
            , "Type more characters of the ID."
            )
        EmptyReason field ->
            ( "The reason (" <> field <> ") is empty."
            , "Every change keeps its reason so it can be explained later."
            , "Write the reason."
            )
        NonPositiveAmount n ->
            ( "The amount " <> T.show n <> " is not positive."
            , "A line's amount is more than zero; the side decides its direction."
            , "Enter an amount above zero."
            )
        UnsupportedCurrencyCode c ->
            ( "The currency " <> c <> " is not supported."
            , "The book records amounts in supported currencies only."
            , "Use the book's currency (for example JPY)."
            )
        InvalidContentHash _ ->
            ( "The content hash is not in a readable form."
            , "A hash is an algorithm name and hexadecimal digits."
            , "Copy the hash as shown."
            )
        InvalidDateRange from to ->
            ( "The range starts " <> T.show from <> ", after its end " <> T.show to <> "."
            , "A range starts on or before its end."
            , "Swap or correct the dates."
            )
        InvalidRegistrationNumber _ ->
            ( "The invoice registration number is not in the right form."
            , "It is T followed by 13 digits."
            , "Check the number on the invoice."
            )
        AmbiguousCounterpartyName _ cs ->
            ( "Several active counterparties have this name: " <> T.intercalate ", " cs <> "."
            , "A counterparty entered by name must be one."
            , "Enter the counterparty's ID instead."
            )
    Japanese -> \case
        UnknownAccountCode c ->
            ("コード " <> c <> " の勘定科目はありません。", "勘定科目は科目表のコードで入力します。", "科目表でコードを確かめてください。")
        UnknownSubaccountCode a s ->
            ("勘定科目 " <> a <> " に補助科目 " <> s <> " はありません。", "補助科目は、属する勘定科目の中のコードで入力します。", "その科目の補助科目を確かめてください。")
        UnknownReference r ->
            ("ID " <> r <> " の記録はこの帳簿にありません。", "記録は ID で指定します。", "一覧で ID を確かめてください。")
        AmbiguousReference r cs ->
            ( "ID " <> r <> " に当てはまる記録が複数あります：" <> T.intercalate ", " cs <> "。"
            , "短縮 ID は一つの記録だけを指す必要があります。"
            , "ID をもう少し長く入力してください。"
            )
        WrongReferenceKind r ->
            ( "ID " <> r <> " は、この欄で指定する種類の記録ではありません。"
            , "欄ごとに指定できる記録の種類が決まっています。"
            , "ID の接頭辞（仕訳なら JE- など）を確かめてください。"
            )
        MalformedReference r ->
            ("ID " <> r <> " を読み取れません。", "ID は接頭辞と 16 進の数字でできています。", "一覧から ID を写してください。")
        TooShortReference r ->
            ("ID " <> r <> " が短すぎます。", "短縮 ID には、確かめられるだけの桁数が必要です。", "ID をもう少し長く入力してください。")
        EmptyReason field ->
            ("理由（" <> field <> "）が空です。", "後から説明できるよう、変更にはすべて理由を残します。", "理由を書いてください。")
        NonPositiveAmount n ->
            ("金額 " <> T.show n <> " が正ではありません。", "明細の金額は 0 より大きく、向きは借方・貸方で決まります。", "0 より大きい金額を入力してください。")
        UnsupportedCurrencyCode c ->
            ("通貨 " <> c <> " には対応していません。", "帳簿は対応する通貨でだけ金額を記録します。", "帳簿の通貨（JPY など）を使ってください。")
        InvalidContentHash _ ->
            ("内容のハッシュを読み取れません。", "ハッシュはアルゴリズムの名前と 16 進の数字でできています。", "表示されたとおりに写してください。")
        InvalidDateRange from to ->
            ( "期間の開始 " <> T.show from <> " が終了 " <> T.show to <> " より後です。"
            , "期間の開始は終了以前でなければなりません。"
            , "日付を入れ替えるか直してください。"
            )
        InvalidRegistrationNumber _ ->
            ("適格請求書発行事業者の登録番号の形式が違います。", "登録番号は T と 13 桁の数字です。", "請求書の番号を確かめてください。")
        AmbiguousCounterpartyName _ cs ->
            ( "この名前の有効な取引先が複数あります：" <> T.intercalate ", " cs <> "。"
            , "名前で指定する取引先は一つに決まる必要があります。"
            , "取引先の ID で指定してください。"
            )
