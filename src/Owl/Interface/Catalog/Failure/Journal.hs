{- | 文言：仕訳の業務規則による拒否（11.5, UX-012, 付録 D の E-JNL・E-ACC・E-MST・E-PRD）。

構成子ごとに、コード・何が起きたか（どの明細・どの科目か）・なぜ・どう直すかを示す。
摘要・取引先名・証憑の内容は出さない（NFR-SEC-007）。科目はコードと名前、記録は短縮 ID で示す。
-}
module Owl.Interface.Catalog.Failure.Journal
    ( journalExplanation
    )
where

import Data.Text (Text)

import Data.Text qualified as T

import Owl.Domain.Counterparty (CounterpartyProblem (..))
import Owl.Domain.Ledger.JournalEntry (JournalError (..), PostingKey (..))
import Owl.Domain.Period.FiscalYear (PeriodId (..))
import Owl.Domain.Shared.Id (displayId)
import Owl.Domain.Shared.Money (Money (..))
import Owl.Interface.Catalog.Failure (Explanation (..), FailureLabels (..))
import Owl.Interface.Catalog.Language (Language (..))


journalExplanation :: Language -> FailureLabels -> JournalError -> Explanation
journalExplanation lang labels e = Explanation (codeOf e) what why fix
    where
        (what, why, fix) = textOf lang labels e


codeOf :: JournalError -> Text
codeOf = \case
    EntryNotFound _ -> "E-SHR-003"
    DuplicateEntryId _ -> "E-JNL-010"
    NotDraft _ -> "E-JNL-011"
    LineNotFound _ _ -> "E-JNL-012"
    ReversalOnlyViaReverse -> "E-JNL-013"
    OriginKindMismatch -> "E-JNL-014"
    NoDebitLine -> "E-JNL-015"
    NoCreditLine -> "E-JNL-016"
    Unbalanced _ _ -> "E-JNL-001"
    UnknownAccountOnLine _ _ -> "E-JNL-003"
    AggregateAccountOnLine _ _ -> "E-ACC-002"
    InactiveAccountOnLine _ _ -> "E-JNL-004"
    SubaccountAccountMismatch {} -> "E-ACC-006"
    InactiveSubaccountOnLine _ _ -> "E-JNL-017"
    RequiredSubaccountMissing _ _ -> "E-ACC-007"
    CounterpartyUnavailableOnLine _ _ UnknownCounterparty -> "E-MST-003"
    CounterpartyUnavailableOnLine _ _ InactiveCounterparty -> "E-MST-004"
    OutsideFiscalYears _ -> "E-PRD-002"
    PeriodClosed _ -> "E-JNL-005"
    DuplicatePostingKey _ _ -> "E-JNL-006"
    PossibleDuplicate _ -> "E-JNL-009"
    OpeningNotOnFirstDay _ -> "E-JNL-018"
    OpeningExists _ -> "E-JNL-019"
    NotPosted _ -> "E-JNL-020"
    AlreadyReversed _ _ -> "E-JNL-007"
    CannotReverseReversal _ -> "E-JNL-021"
    ReversalBeforeOriginal _ -> "E-JNL-022"
    HasActiveClearings _ _ -> "E-JNL-008"
    HasActiveAdjustments _ _ -> "E-JNL-023"
    CannotAmendAdjustment _ -> "E-JNL-024"
    AmendmentBeforeOriginal _ -> "E-JNL-025"
    AmendmentOnlyViaCommand -> "E-JNL-026"
    CorrectionGroupMismatch _ -> "E-JNL-027"
    NoEffectiveChange -> "E-JNL-028"


textOf :: Language -> FailureLabels -> JournalError -> (Text, Text, Text)
textOf lang FailureLabels {accountLabel = account, subaccountLabel = subaccount, entryLabel = entry} = case lang of
    English -> \case
        EntryNotFound e ->
            ( "Journal entry " <> entry e <> " does not exist in this book."
            , "Only recorded entries can be referred to."
            , "Check the entry's ID in the journal list."
            )
        DuplicateEntryId e ->
            ( "Journal entry " <> entry e <> " already exists."
            , "Each entry has its own ID."
            , "Try again; a new ID is issued each time."
            )
        NotDraft e ->
            ( "Journal entry " <> entry e <> " is not a draft."
            , "Only drafts can be edited; posted entries are corrected by new entries."
            , "Reverse or correct the entry instead."
            )
        LineNotFound e n ->
            ( "Entry " <> entry e <> " has no line " <> T.show n <> "."
            , "Only existing lines can be changed."
            , "Check the line numbers of the entry."
            )
        ReversalOnlyViaReverse ->
            ( "A reversing entry was submitted as an ordinary entry."
            , "Reversals are recorded only by the reverse operation, so they stay linked to the original."
            , "Use the reverse operation on the original entry."
            )
        OriginKindMismatch ->
            ( "The entry's origin does not match the operation."
            , "Each operation records entries of its own kind."
            , "Use the operation meant for this kind of entry."
            )
        NoDebitLine ->
            ( "The entry has no debit line."
            , "An entry needs at least one debit and one credit line."
            , "Enter a debit account."
            )
        NoCreditLine ->
            ( "The entry has no credit line."
            , "An entry needs at least one debit and one credit line."
            , "Enter a credit account."
            )
        Unbalanced d c ->
            ( "Debits " <> money d <> " and credits " <> money c <> " differ."
            , "A posted entry must have equal debit and credit totals (J1)."
            , "Correct the amounts so both sides are equal."
            )
        UnknownAccountOnLine n a ->
            ( "Line " <> T.show n <> " uses account " <> account a <> ", which is not in the chart."
            , "Lines can only use accounts in the book's chart (J4)."
            , "Choose an account from the chart."
            )
        AggregateAccountOnLine n a ->
            ( "Line " <> T.show n <> " uses " <> account a <> ", a summary account."
            , "Only postable accounts can be used on a line; a summary account only totals the accounts below it (A3)."
            , "Choose a postable account under it (usually a code with more digits)."
            )
        InactiveAccountOnLine n a ->
            ( "Line " <> T.show n <> " uses " <> account a <> ", which is deactivated."
            , "Deactivated accounts take no new postings (J4)."
            , "Choose an active account, or reactivate this one first."
            )
        SubaccountAccountMismatch n s a ->
            ( "Line "
                <> T.show n
                <> " uses sub-account "
                <> subaccount s
                <> ", which does not belong to "
                <> account a
                <> "."
            , "A sub-account can only be used with its own account (A9)."
            , "Choose a sub-account of this account."
            )
        InactiveSubaccountOnLine n s ->
            ( "Line " <> T.show n <> " uses sub-account " <> subaccount s <> ", which is deactivated."
            , "Deactivated sub-accounts take no new postings."
            , "Choose an active sub-account, or reactivate it first."
            )
        RequiredSubaccountMissing n a ->
            ( "Line " <> T.show n <> " uses " <> account a <> " without a sub-account."
            , "This account requires a sub-account on every line (A9)."
            , "Add a sub-account of this account."
            )
        CounterpartyUnavailableOnLine n c UnknownCounterparty ->
            ( "Line " <> T.show n <> " refers to counterparty " <> displayId c <> ", which is not registered."
            , "Lines can only refer to registered counterparties (J13)."
            , "Register the counterparty first, or leave it empty."
            )
        CounterpartyUnavailableOnLine n c InactiveCounterparty ->
            ( "Line " <> T.show n <> " refers to counterparty " <> displayId c <> ", which is deactivated."
            , "Deactivated counterparties take no new references (MS4)."
            , "Choose an active counterparty, or reactivate it first."
            )
        OutsideFiscalYears d ->
            ( "The date " <> T.show d <> " is outside every fiscal year of the book."
            , "An entry must fall in a fiscal year (PR3)."
            , "Correct the date, or add the fiscal year first."
            )
        PeriodClosed (PeriodId p) ->
            ( "The period " <> p <> " is closed."
            , "A closed period takes no new postings (J5)."
            , "Use a date in an open period, or reopen the period."
            )
        DuplicatePostingKey (PostingKey k) e ->
            ( "The posting key " <> k <> " was already used by " <> entry e <> "."
            , "The same posting is recorded only once (J7)."
            , "Check that this is not already recorded."
            )
        PossibleDuplicate es ->
            ( "A similar entry already exists: " <> entries entry es <> "."
            , "Entries with the same date, accounts and amount are likely duplicates."
            , "Check those entries; confirm explicitly if this one is different."
            )
        OpeningNotOnFirstDay d ->
            ( "The opening entry is dated " <> T.show d <> "."
            , "An opening entry falls on the first day of the fiscal year."
            , "Use the first day of the fiscal year."
            )
        OpeningExists e ->
            ( "An opening entry already exists: " <> entry e <> "."
            , "A fiscal year has one opening entry."
            , "Correct the existing opening entry instead."
            )
        NotPosted e ->
            ( "Journal entry " <> entry e <> " is not posted."
            , "Only posted entries can be reversed or corrected."
            , "Post the entry first, or edit the draft."
            )
        AlreadyReversed e r ->
            ( "Journal entry " <> entry e <> " is already reversed by " <> entry r <> "."
            , "An entry is reversed only once (J8)."
            , "Nothing to do; correct the reversal if needed."
            )
        CannotReverseReversal e ->
            ( "Journal entry " <> entry e <> " is itself a reversal."
            , "A reversal is not reversed again; record a new entry instead."
            , "Record the correct entry as a new one."
            )
        ReversalBeforeOriginal d ->
            ( "The reversal is dated " <> T.show d <> ", before the original entry."
            , "A reversal cannot precede the entry it reverses."
            , "Use a date on or after the original entry."
            )
        HasActiveClearings e cs ->
            ( "Journal entry " <> entry e <> " is cleared by " <> T.show (length cs) <> " clearing(s)."
            , "An entry with active clearings is reversed together with them (J10)."
            , "Reverse it with its clearings, or cancel the clearings first."
            )
        HasActiveAdjustments e es ->
            ( "Journal entry " <> entry e <> " has adjustments: " <> entries entry es <> "."
            , "An entry with adjustments is corrected together with them."
            , "Correct the adjustments first, or correct them together."
            )
        CannotAmendAdjustment e ->
            ( "Journal entry " <> entry e <> " is an adjustment."
            , "An adjustment is not amended again; amend the original entry."
            , "Amend the original entry instead."
            )
        AmendmentBeforeOriginal d ->
            ( "The amendment is dated " <> T.show d <> ", before the original entry."
            , "An amendment cannot precede the entry it amends."
            , "Use a date on or after the original entry."
            )
        AmendmentOnlyViaCommand ->
            ( "An amendment was submitted as an ordinary entry."
            , "Amendments are recorded only by the correction operation, so they stay linked to the original."
            , "Use the correction operation on the original entry."
            )
        CorrectionGroupMismatch es ->
            ( "The entries do not form one correction: " <> entries entry es <> "."
            , "A correction applies to one original entry and its own adjustments."
            , "Correct the entries one original at a time."
            )
        NoEffectiveChange ->
            ( "The correction changes nothing."
            , "A correction must change an amount, account or date."
            , "Change what needs correcting, or cancel."
            )
    Japanese -> \case
        EntryNotFound e ->
            ("仕訳 " <> entry e <> " はこの帳簿にありません。", "記録済みの仕訳だけを参照できます。", "仕訳の一覧で ID を確かめてください。")
        DuplicateEntryId e ->
            ("仕訳 " <> entry e <> " は既にあります。", "仕訳の ID は一つずつ異なります。", "もう一度試してください（ID は毎回新しく発行します）。")
        NotDraft e ->
            ("仕訳 " <> entry e <> " は下書きではありません。", "変更できるのは下書きだけです。転記済みの仕訳は新しい仕訳で訂正します。", "取消か訂正を使ってください。")
        LineNotFound e n ->
            ("仕訳 " <> entry e <> " に明細 " <> T.show n <> " はありません。", "変更できるのは既にある明細だけです。", "仕訳の明細の番号を確かめてください。")
        ReversalOnlyViaReverse ->
            ("取消の仕訳を通常の仕訳として送りました。", "取消は元の仕訳と結び付けるため、取消の操作でだけ記録します。", "元の仕訳に取消の操作を使ってください。")
        OriginKindMismatch ->
            ("仕訳の由来が操作と合いません。", "操作ごとに、記録できる仕訳の種類が決まっています。", "この種類の仕訳のための操作を使ってください。")
        NoDebitLine ->
            ("借方の明細がありません。", "仕訳には借方と貸方の明細が少なくとも一つずつ必要です。", "借方の科目を入力してください。")
        NoCreditLine ->
            ("貸方の明細がありません。", "仕訳には借方と貸方の明細が少なくとも一つずつ必要です。", "貸方の科目を入力してください。")
        Unbalanced d c ->
            ( "借方の合計 " <> money d <> " と貸方の合計 " <> money c <> " が一致しません。"
            , "転記する仕訳は、借方と貸方の合計が等しくなければなりません（J1）。"
            , "両方の合計が等しくなるよう金額を直してください。"
            )
        UnknownAccountOnLine n a ->
            ( "明細 " <> T.show n <> " の勘定科目 " <> account a <> " は科目表にありません。"
            , "明細には帳簿の科目表にある科目だけを使えます（J4）。"
            , "科目表から科目を選んでください。"
            )
        AggregateAccountOnLine n a ->
            ( "明細 " <> T.show n <> " の勘定科目 " <> account a <> " は集計用の科目です。"
            , "明細には転記できる科目だけを使えます。集計用の科目は下位の科目を合計するためのものです（A3）。"
            , "その下位にある転記できる科目（ふつうはコードの桁が多い科目）を選んでください。"
            )
        InactiveAccountOnLine n a ->
            ( "明細 " <> T.show n <> " の勘定科目 " <> account a <> " は無効にしてあります。"
            , "無効にした科目には新しく転記できません（J4）。"
            , "有効な科目を選ぶか、先にこの科目を有効に戻してください。"
            )
        SubaccountAccountMismatch n s a ->
            ( "明細 " <> T.show n <> " の補助科目 " <> subaccount s <> " は " <> account a <> " の補助科目ではありません。"
            , "補助科目は、それが属する勘定科目とだけ使えます（A9）。"
            , "この勘定科目の補助科目を選んでください。"
            )
        InactiveSubaccountOnLine n s ->
            ( "明細 " <> T.show n <> " の補助科目 " <> subaccount s <> " は無効にしてあります。"
            , "無効にした補助科目には新しく転記できません。"
            , "有効な補助科目を選ぶか、先に有効に戻してください。"
            )
        RequiredSubaccountMissing n a ->
            ( "明細 " <> T.show n <> " の勘定科目 " <> account a <> " に補助科目がありません。"
            , "この科目は、どの明細にも補助科目の指定が必要です（A9）。"
            , "この科目の補助科目を指定してください。"
            )
        CounterpartyUnavailableOnLine n c UnknownCounterparty ->
            ( "明細 " <> T.show n <> " の取引先 " <> displayId c <> " は登録されていません。"
            , "明細には登録済みの取引先だけを使えます（J13）。"
            , "先に取引先を登録するか、取引先を空にしてください。"
            )
        CounterpartyUnavailableOnLine n c InactiveCounterparty ->
            ( "明細 " <> T.show n <> " の取引先 " <> displayId c <> " は無効にしてあります。"
            , "無効にした取引先は新しく参照できません（MS4）。"
            , "有効な取引先を選ぶか、先に有効に戻してください。"
            )
        OutsideFiscalYears d ->
            ( "日付 " <> T.show d <> " は帳簿のどの会計年度にも入りません。"
            , "仕訳の日付は会計年度の中になければなりません（PR3）。"
            , "日付を直すか、先にその会計年度を追加してください。"
            )
        PeriodClosed (PeriodId p) ->
            ("会計期間 " <> p <> " は締めてあります。", "締めた期間には新しく転記できません（J5）。", "開いている期間の日付を使うか、期間を再び開いてください。")
        DuplicatePostingKey (PostingKey k) e ->
            ("転記のキー " <> k <> " は仕訳 " <> entry e <> " で使われています。", "同じ転記は一度だけ記録します（J7）。", "既に記録していないか確かめてください。")
        PossibleDuplicate es ->
            ( "よく似た仕訳が既にあります：" <> entries entry es <> "。"
            , "日付・科目・金額が同じ仕訳は、二重の記録の可能性があります。"
            , "その仕訳を確かめ、別の取引なら明示的に確認して記録してください。"
            )
        OpeningNotOnFirstDay d ->
            ("開始仕訳の日付が " <> T.show d <> " です。", "開始仕訳は会計年度の初日に記録します。", "会計年度の初日を使ってください。")
        OpeningExists e ->
            ("開始仕訳は既にあります：" <> entry e <> "。", "会計年度の開始仕訳は一つです。", "既にある開始仕訳を訂正してください。")
        NotPosted e ->
            ("仕訳 " <> entry e <> " は転記されていません。", "取消・訂正できるのは転記済みの仕訳だけです。", "先に転記するか、下書きを直してください。")
        AlreadyReversed e r ->
            ( "仕訳 " <> entry e <> " は仕訳 " <> entry r <> " で取消済みです。"
            , "仕訳の取消は一度だけです（J8）。"
            , "必要なら、取消の仕訳のほうを訂正してください。"
            )
        CannotReverseReversal e ->
            ("仕訳 " <> entry e <> " は取消の仕訳です。", "取消の仕訳はさらに取り消しません。新しい仕訳で記録します。", "正しい内容を新しい仕訳として記録してください。")
        ReversalBeforeOriginal d ->
            ("取消の日付 " <> T.show d <> " が元の仕訳より前です。", "取消は元の仕訳より前の日付にできません。", "元の仕訳の日付以降を使ってください。")
        HasActiveClearings e cs ->
            ( "仕訳 " <> entry e <> " には有効な消込が " <> T.show (length cs) <> " 件あります。"
            , "消込のある仕訳は、消込と一緒に取り消します（J10）。"
            , "消込ごと取り消すか、先に消込を取り消してください。"
            )
        HasActiveAdjustments e es ->
            ( "仕訳 " <> entry e <> " には差額修正があります：" <> entries entry es <> "。"
            , "差額修正のある仕訳は、差額修正と一緒に訂正します。"
            , "先に差額修正を訂正するか、まとめて訂正してください。"
            )
        CannotAmendAdjustment e ->
            ("仕訳 " <> entry e <> " は差額修正の仕訳です。", "差額修正をさらに修正せず、元の仕訳を修正します。", "元の仕訳を修正してください。")
        AmendmentBeforeOriginal d ->
            ("修正の日付 " <> T.show d <> " が元の仕訳より前です。", "修正は元の仕訳より前の日付にできません。", "元の仕訳の日付以降を使ってください。")
        AmendmentOnlyViaCommand ->
            ("修正の仕訳を通常の仕訳として送りました。", "修正は元の仕訳と結び付けるため、訂正の操作でだけ記録します。", "元の仕訳に訂正の操作を使ってください。")
        CorrectionGroupMismatch es ->
            ( "一つの訂正にまとまらない仕訳です：" <> entries entry es <> "。"
            , "訂正は、一つの元の仕訳とその差額修正にだけ適用します。"
            , "元の仕訳ごとに分けて訂正してください。"
            )
        NoEffectiveChange ->
            ("訂正しても何も変わりません。", "訂正では、金額・科目・日付のどれかを変える必要があります。", "直したい箇所を変えるか、取りやめてください。")


money :: Money -> Text
money m = T.show (minor m) <> " " <> T.show (currency m)


entries :: (a -> Text) -> [a] -> Text
entries label = T.intercalate ", " . map label
