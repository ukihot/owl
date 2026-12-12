{- | 文言：入力欄・ユースケース・保存の失敗。何が起きたか・帳簿が変わっていないこと・どう直すかを示す。

規則の名前（構成子）は言語によらずそのまま示す（照会や問い合わせで同じ名前を使えるように）。
-}
module Interface.Catalog.Failure
    ( FailureMessage (..)
    , failureText
    , isKeyStoreUnavailable
    , Explanation (..)
    , explanationLines
    , namedAccount
    , FailureLabels (..)
    , nameSeparator
    , listSeparator
    , detailIndent
    , wrapperSuffix
    )
where

import Data.List (isPrefixOf)
import Data.Text (Text)

import Data.Text qualified as T

import Domain.Book.Account (AccountId, SubaccountId)
import Domain.Ledger.JournalEntry (EntryId)
import Interface.Catalog.Language (Language (..))


-- | 失敗の説明（11.5, UX-012）：コード・何が起きたか（どの情報か）・なぜ・どう直すか。
data Explanation = Explanation {
    explanationCode :: Text
    , explanationWhat :: Text
    , explanationWhy :: Text
    , explanationFix :: Text
    }
    deriving stock (Eq, Ord, Show)


-- | 失敗の説明で記録を示す表示（科目はコードと名前、記録は帳簿の中で一意な短縮 ID）。
data FailureLabels = FailureLabels {
    accountLabel :: AccountId -> Text
    , subaccountLabel :: SubaccountId -> Text
    , entryLabel :: EntryId -> Text
    }


data FailureMessage
    = RequestUnreadable
    | BookRefused
    | CorrectAndRetry
    | TransactionNotApplied Text
    | NothingToRecordMessage
    | DivergedMessage
    | MergeFirst
    | LockedMessage
    | StaleMessage
    | ReopenToSeeLatest
    | AlreadyStoredMessage
    | UnlockHint
    | CorruptFile Text
    | NewerFormat Text Int
    | IdentityMissing Text
    | BookAlreadyThere Text
    | ChooseAnotherFolder
    | TwoContents Text
    | IntegrityFailed Text
    | RestoreFromBackup
    | NotOneHistory Text
    | CannotReplay Text
    | WriteFailed Text
    | CheckFolder
    | KeyStoreUnavailableMessage
    | KeyStoreHint
    | WhyLabel
    | FixLabel
    deriving stock (Eq, Show)


failureText :: Language -> FailureMessage -> Text
failureText = \case
    English -> \case
        RequestUnreadable -> "The request could not be read; nothing was recorded:"
        BookRefused -> "The book refused the change; nothing was recorded:"
        CorrectAndRetry -> "Correct the input and try again."
        TransactionNotApplied name -> "The transaction could not be applied: " <> name
        NothingToRecordMessage -> "There is nothing to record."
        DivergedMessage -> "The book has diverged into branches, so nothing was recorded."
        MergeFirst -> "Merge the branches before recording again."
        LockedMessage -> "Another process is writing the book; nothing was recorded. Try again."
        StaleMessage -> "The book changed on disk since it was opened; nothing was recorded."
        ReopenToSeeLatest -> "Quit and reopen owl to see the latest book."
        AlreadyStoredMessage -> "A transaction with the same id is already stored; nothing was overwritten. Try again."
        UnlockHint ->
            "If no other owl is running, the lock was left by an interruption: release it with owl unlock --force."
        CorruptFile path -> "A file of the book cannot be read or was replaced: " <> path
        NewerFormat path n ->
            "The book was written in a newer format ("
                <> T.show n
                <> ") than this OWL reads: "
                <> path
                <> ". Update OWL."
        IdentityMissing path -> "owl.toml is missing although the book has records: " <> path
        BookAlreadyThere path -> "This folder already holds a book, so a new one was not created: " <> path
        ChooseAnotherFolder -> "Open that book, or start OWL in another folder to create a new one."
        TwoContents tx -> "Two different contents share one transaction id: " <> tx
        IntegrityFailed names -> "The book failed the integrity check, so it can be viewed but not changed: " <> names
        RestoreFromBackup -> "Restore it from a backup."
        NotOneHistory names -> "The stored transactions do not form one history: " <> names
        CannotReplay name -> "The stored transactions cannot be replayed: " <> name
        WriteFailed reason -> "The book could not be written: " <> reason
        CheckFolder -> "Check the folder's permissions and free space."
        KeyStoreUnavailableMessage ->
            "The OS credential store is unavailable, so nothing was recorded (E-CRY-001). OWL does not fall back to a plaintext key file."
        KeyStoreHint ->
            "On Linux, start a Secret Service provider (e.g. gnome-keyring or kwallet) in your desktop session; in headless or WSL environments, run OWL where such a provider is available."
        WhyLabel -> "Why: "
        FixLabel -> "Fix: "
    Japanese -> \case
        RequestUnreadable -> "要求を読み取れませんでした。何も記録していません："
        BookRefused -> "帳簿が変更を受け付けませんでした。何も記録していません："
        CorrectAndRetry -> "入力を直して、もう一度試してください。"
        TransactionNotApplied name -> "取引を反映できませんでした：" <> name
        NothingToRecordMessage -> "記録するものがありません。"
        DivergedMessage -> "帳簿が分岐しているため、何も記録していません。"
        MergeFirst -> "分岐を統合してから、もう一度記録してください。"
        LockedMessage -> "別の処理が帳簿に書き込み中のため、何も記録していません。もう一度試してください。"
        StaleMessage -> "開いた後に帳簿が変わったため、何も記録していません。"
        ReopenToSeeLatest -> "owl を終了して開き直すと、最新の帳簿を表示します。"
        AlreadyStoredMessage -> "同じ ID の Tx が既に保存されているため、上書きしていません。もう一度試してください。"
        UnlockHint -> "ほかに owl が動いていなければ、中断で残ったロックです。owl unlock --force で解除してください。"
        CorruptFile path -> "帳簿のファイルを読めないか、差し替えられています：" <> path
        NewerFormat path n -> "この OWL より新しい形式（" <> T.show n <> "）の帳簿です：" <> path <> "。OWL を更新してください。"
        IdentityMissing path -> "記録があるのに owl.toml がありません：" <> path
        BookAlreadyThere path -> "このフォルダには既に帳簿があるため、新しい帳簿を作りませんでした：" <> path
        ChooseAnotherFolder -> "その帳簿を開くか、新しい帳簿は別のフォルダで OWL を起動して作ってください。"
        TwoContents tx -> "一つの Tx ID に異なる内容があります：" <> tx
        IntegrityFailed names -> "帳簿が完全性の検査に通らないため、照会だけができ、変更はできません：" <> names
        RestoreFromBackup -> "バックアップから復元してください。"
        NotOneHistory names -> "保存された Tx が一つの履歴になっていません：" <> names
        CannotReplay name -> "保存された Tx を再生できません：" <> name
        WriteFailed reason -> "帳簿に書き込めませんでした：" <> reason
        CheckFolder -> "フォルダの権限と空き容量を確かめてください。"
        KeyStoreUnavailableMessage ->
            "OSの資格情報ストアが使えないため、何も記録していません（E-CRY-001）。平文の鍵ファイルには切り替えません。"
        KeyStoreHint ->
            "Linuxでは、デスクトップセッションでSecret Serviceを提供するデーモン（gnome-keyringやkwalletなど）を起動してください。headless環境やWSLでは、そのような提供元が使える環境でOWLを実行してください。"
        WhyLabel -> "理由："
        FixLabel -> "直し方："


-- | 説明の行：1 行目にコードと何が起きたか、続けて理由と直し方。
explanationLines :: Language -> Explanation -> [Text]
explanationLines lang (Explanation code what why fix) =
    [ "[" <> code <> "] " <> what
    , detailIndent <> failureText lang WhyLabel <> why
    , detailIndent <> failureText lang FixLabel <> fix
    ]


-- | 科目のコードと名前。
namedAccount :: Text -> Text -> Text
namedAccount code name = code <> " " <> name


-- | 包む規則の名前と中身の名前の区切り。
nameSeparator :: Text
nameSeparator = " / "


listSeparator :: Text
listSeparator = ", "


-- | 詳細の行の字下げ。
detailIndent :: Text
detailIndent = "  "


-- | 中身の規則を包む構成子の名前の末尾（@…Error@）。
wrapperSuffix :: String
wrapperSuffix = "Error"


-- | 保存の失敗が、資格情報ストアが使えないこと（E-CRY-001）によるか。
isKeyStoreUnavailable :: String -> Bool
isKeyStoreUnavailable = isPrefixOf "E-CRY-001"
