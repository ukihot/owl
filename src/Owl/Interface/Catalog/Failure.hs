{- | 文言：入力欄・ユースケース・保存の失敗。何が起きたか・帳簿が変わっていないこと・どう直すかを示す。

規則の名前（構成子）は言語によらずそのまま示す（照会や問い合わせで同じ名前を使えるように）。
-}
module Owl.Interface.Catalog.Failure
    ( FailureMessage (..)
    , failureText
    , nameSeparator
    , listSeparator
    , detailIndent
    , wrapperSuffix
    )
where

import Data.Text (Text)

import Owl.Interface.Catalog.Language (Language (..))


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
    | CorruptFile Text
    | RestoreFromBackup
    | NotOneHistory Text
    | CannotReplay Text
    | WriteFailed Text
    | CheckFolder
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
        CorruptFile path -> "A transaction file cannot be read: " <> path
        RestoreFromBackup -> "Restore it from a backup."
        NotOneHistory names -> "The stored transactions do not form one history: " <> names
        CannotReplay name -> "The stored transactions cannot be replayed: " <> name
        WriteFailed reason -> "The book could not be written: " <> reason
        CheckFolder -> "Check the folder's permissions and free space."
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
        CorruptFile path -> "Tx のファイルを読めません：" <> path
        RestoreFromBackup -> "バックアップから復元してください。"
        NotOneHistory names -> "保存された Tx が一つの履歴になっていません：" <> names
        CannotReplay name -> "保存された Tx を再生できません：" <> name
        WriteFailed reason -> "帳簿に書き込めませんでした：" <> reason
        CheckFolder -> "フォルダの権限と空き容量を確かめてください。"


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
