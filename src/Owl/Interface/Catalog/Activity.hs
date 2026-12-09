-- | 文言：画面の遷移を待つ間に右下へ出す処理中の表示（設計書 11.7.1）。
module Owl.Interface.Catalog.Activity
    ( Activity (..)
    , activityText
    , elapsedText
    )
where

import Data.Text (Text)

import Data.Text qualified as T

import Owl.Interface.Catalog.Language (Language (..))


-- | 待っている処理。
data Activity
    = CreatingBook
    | RecordingTransaction
    | ReversingJournal
    | SavingSettings
    | SavingMaster
    deriving stock (Bounded, Enum, Eq, Show)


activityText :: Language -> Activity -> Text
activityText = \case
    English -> \case
        CreatingBook -> "creating the book"
        RecordingTransaction -> "recording the transaction"
        ReversingJournal -> "reversing the journal"
        SavingSettings -> "saving settings"
        SavingMaster -> "saving master data"
    Japanese -> \case
        CreatingBook -> "帳簿を作成中"
        RecordingTransaction -> "取引を記録中"
        ReversingJournal -> "仕訳を取消中"
        SavingSettings -> "設定を保存中"
        SavingMaster -> "マスタを保存中"


-- | 待った秒数（1 秒以上のときだけ添える）。
elapsedText :: Language -> Int -> Text
elapsedText = \case
    English -> \s -> " · " <> T.show s <> "s"
    Japanese -> \s -> " · " <> T.show s <> " 秒"
