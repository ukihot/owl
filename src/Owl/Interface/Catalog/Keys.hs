{- | 文言：画面ごとの既定のキーと操作の説明（設計書 11.7）。下部の案内の書式も持つ。

マスタ画面を開く @m@ は、文字を入力する画面（入力欄）を除くすべての画面で受け付ける。
-}
module Owl.Interface.Catalog.Keys
    ( journalKeys
    , settingsKeys
    , masterKeys
    , formKeys
    , hintLine
    )
where

import Brick.Keybindings (Binding, bind, ppBinding)
import Data.Text (Text)

import Data.Text qualified as T
import Graphics.Vty qualified as Vty

import Owl.Interface.Catalog.Language (Language (..))
import Owl.Interface.Controller.Form (FormKey (..))
import Owl.Interface.Controller.Journal.JournalList (JournalKey (..))
import Owl.Interface.Controller.Keys (ScreenKeys (..))
import Owl.Interface.Controller.Master.MasterList (MasterKey (..))
import Owl.Interface.Controller.Preferences.Settings (SettingsKey (..))


masterKey :: Binding
masterKey = bind 'm'


journalKeys :: Language -> ScreenKeys JournalKey
journalKeys lang = ScreenKeys keys (say lang)
    where
        keys = \case
            JournalPrevious -> [bind Vty.KUp]
            JournalNext -> [bind Vty.KDown]
            NewTransaction -> [bind 'n']
            ReverseSelected -> [bind 'r']
            OpenMasterFromJournal -> [masterKey]
            OpenSettings -> [bind 's']
            Quit -> [bind 'q', bind Vty.KEsc]
        say = \case
            English -> \case
                JournalPrevious -> "previous"
                JournalNext -> "next"
                NewTransaction -> "new transaction"
                ReverseSelected -> "reverse selected"
                OpenMasterFromJournal -> "master data"
                OpenSettings -> "settings"
                Quit -> "quit"
            Japanese -> \case
                JournalPrevious -> "前へ"
                JournalNext -> "次へ"
                NewTransaction -> "取引の記録"
                ReverseSelected -> "選んだ仕訳の取消"
                OpenMasterFromJournal -> "マスタ"
                OpenSettings -> "設定"
                Quit -> "終了"


settingsKeys :: Language -> ScreenKeys SettingsKey
settingsKeys lang = ScreenKeys keys (say lang)
    where
        keys = \case
            SettingsPrevious -> [bind Vty.KUp]
            SettingsNext -> [bind Vty.KDown]
            ValuePrevious -> [bind Vty.KLeft]
            ValueNext -> [bind Vty.KRight]
            SaveSettings -> [bind Vty.KEnter]
            CancelSettings -> [bind Vty.KEsc]
            OpenMasterFromSettings -> [masterKey]
        say = \case
            English -> \case
                SettingsPrevious -> "previous"
                SettingsNext -> "next"
                ValuePrevious -> "previous value"
                ValueNext -> "next value"
                SaveSettings -> "save"
                CancelSettings -> "cancel"
                OpenMasterFromSettings -> "master data (discard changes)"
            Japanese -> \case
                SettingsPrevious -> "前へ"
                SettingsNext -> "次へ"
                ValuePrevious -> "前の値"
                ValueNext -> "次の値"
                SaveSettings -> "保存"
                CancelSettings -> "取消"
                OpenMasterFromSettings -> "マスタ（変更を破棄）"


masterKeys :: Language -> ScreenKeys MasterKey
masterKeys lang = ScreenKeys keys (say lang)
    where
        keys = \case
            NextTab -> [bind Vty.KRight, bind '\t']
            PreviousTab -> [bind Vty.KLeft, bind Vty.KBackTab]
            MasterPrevious -> [bind Vty.KUp]
            MasterNext -> [bind Vty.KDown]
            CloseMaster -> [bind Vty.KEsc, masterKey]
            QuitFromMaster -> [bind 'q']
        say = \case
            English -> \case
                NextTab -> "next tab"
                PreviousTab -> "previous tab"
                MasterPrevious -> "previous"
                MasterNext -> "next"
                CloseMaster -> "back"
                QuitFromMaster -> "quit"
            Japanese -> \case
                NextTab -> "次のタブ"
                PreviousTab -> "前のタブ"
                MasterPrevious -> "前へ"
                MasterNext -> "次へ"
                CloseMaster -> "戻る"
                QuitFromMaster -> "終了"


formKeys :: Language -> ScreenKeys FormKey
formKeys lang = ScreenKeys keys (say lang)
    where
        keys = \case
            NextField -> [bind '\t']
            PreviousField -> [bind Vty.KBackTab]
            SubmitForm -> [bind Vty.KEnter]
            CancelForm -> [bind Vty.KEsc]
        say = \case
            English -> \case
                NextField -> "next field"
                PreviousField -> "previous field"
                SubmitForm -> "submit"
                CancelForm -> "cancel"
            Japanese -> \case
                NextField -> "次の欄"
                PreviousField -> "前の欄"
                SubmitForm -> "送信"
                CancelForm -> "取消"


-- | 下部の案内の 1 行：キー（複数なら @/@ で区切る）と説明を並べる。
hintLine :: [([Binding], Text)] -> Text
hintLine = T.intercalate "   " . map (\(bs, d) -> T.intercalate "/" (map keyName bs) <> " " <> d)


-- | 矢印のキーは記号で、それ以外は Brick の表記で示す。
keyName :: Binding -> Text
keyName b
    | b == bind Vty.KUp = "↑"
    | b == bind Vty.KDown = "↓"
    | b == bind Vty.KLeft = "←"
    | b == bind Vty.KRight = "→"
    | otherwise = ppBinding b
