{- | 文言：画面ごとの既定のキーと操作の説明（設計書 11.7）。下部の案内の書式も持つ。

マスタ画面を開く @m@ は、文字を入力する画面（入力欄）を除くすべての画面で受け付ける。
-}
module Interface.Catalog.Keys
    ( journalKeys
    , settingsKeys
    , masterKeys
    , formKeys
    , lookupKeys
    , hintLine
    )
where

import Brick.Keybindings (Binding, bind, ctrl, ppBinding)
import Data.Containers.ListUtils (nubOrd)
import Data.Text (Text)

import Data.Text qualified as T
import Graphics.Vty qualified as Vty

import Interface.Catalog.Language (Language (..))
import Interface.Controller.Form (FormKey (..))
import Interface.Controller.Journal.JournalList (JournalKey (..))
import Interface.Controller.Keys (ScreenKeys (..))
import Interface.Controller.Master.Lookup (LookupKey (..))
import Interface.Controller.Master.MasterList (MasterKey (..), MasterTab (..))
import Interface.Controller.Preferences.Settings (SettingsKey (..))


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


{- | マスタ画面のキー。編集の操作はタブごとに使えるものだけを受け付け、案内にも出す
（仕訳辞書は未実装なので編集の操作を出さない）。
-}
masterKeys :: Language -> MasterTab -> ScreenKeys MasterKey
masterKeys lang tab = ScreenKeys keys (say lang)
    where
        keys = \case
            NextTab -> [bind Vty.KRight, bind '\t']
            PreviousTab -> [bind Vty.KLeft, bind Vty.KBackTab]
            MasterPrevious -> [bind Vty.KUp]
            MasterNext -> [bind Vty.KDown]
            AddItem -> on [OfficesTab, AccountsTab, CounterpartiesTab] 'n'
            EditItem -> on [OfficesTab, AccountsTab, CounterpartiesTab] 'e'
            ToggleItem -> on [OfficesTab, AccountsTab, CounterpartiesTab] 'd'
            MakePrimary -> on [OfficesTab] 'p'
            MoveItem -> on [AccountsTab] 'v'
            AddSubItem -> on [AccountsTab] 'b'
            RequirementItem -> on [AccountsTab] 'o'
            CloseMaster -> [bind Vty.KEsc, masterKey]
            QuitFromMaster -> [bind 'q']
        on tabs c = [bind c | tab `elem` tabs]
        say = \case
            English -> \case
                NextTab -> "next tab"
                PreviousTab -> "previous tab"
                MasterPrevious -> "previous"
                MasterNext -> "next"
                AddItem -> "add"
                EditItem -> "change"
                ToggleItem
                    | tab == OfficesTab -> "close"
                    | otherwise -> "stop/resume using"
                MakePrimary -> "make primary"
                MoveItem -> "move"
                AddSubItem -> "add sub-account"
                RequirementItem -> "sub-account required?"
                CloseMaster -> "back"
                QuitFromMaster -> "quit"
            Japanese -> \case
                NextTab -> "次のタブ"
                PreviousTab -> "前のタブ"
                MasterPrevious -> "前へ"
                MasterNext -> "次へ"
                AddItem -> "追加"
                EditItem -> "変更"
                ToggleItem
                    | tab == OfficesTab -> "閉鎖"
                    | otherwise -> "使用の停止・再開"
                MakePrimary -> "主たる拠点にする"
                MoveItem -> "移動"
                AddSubItem -> "補助科目の追加"
                RequirementItem -> "補助科目の指定"
                CloseMaster -> "戻る"
                QuitFromMaster -> "終了"


{- | 入力欄の画面のキー。@withLookup@ は選んだ欄がマスタの項目（科目・取引先・拠点）を受けるか。
そのときだけ、候補を選ぶ @↓@ とマスタを開く @Ctrl+Space@ を受け付ける（FR-MST-007）。
-}
formKeys :: Language -> Bool -> ScreenKeys FormKey
formKeys lang withLookup = ScreenKeys keys (say lang)
    where
        keys = \case
            NextField -> [bind '\t']
            PreviousField -> [bind Vty.KBackTab]
            SubmitForm -> [bind Vty.KEnter]
            CancelForm -> [bind Vty.KEsc]
            ChooseSuggestion -> [bind Vty.KDown | withLookup]
            -- 端末によって Ctrl+Space は Ctrl+@ として届く
            BrowseMaster -> concat [[ctrl ' ', ctrl '@'] | withLookup]
        say = \case
            English -> \case
                NextField -> "next field"
                PreviousField -> "previous field"
                SubmitForm -> "submit"
                CancelForm -> "cancel"
                ChooseSuggestion -> "choose a suggestion"
                BrowseMaster -> "open the master"
            Japanese -> \case
                NextField -> "次の欄"
                PreviousField -> "前の欄"
                SubmitForm -> "送信"
                CancelForm -> "取消"
                ChooseSuggestion -> "候補を選ぶ"
                BrowseMaster -> "マスタを開く"


-- | 候補・マスタの一覧から選ぶ（FR-MST-007）。
lookupKeys :: Language -> ScreenKeys LookupKey
lookupKeys lang = ScreenKeys keys (say lang)
    where
        keys = \case
            PickPrevious -> [bind Vty.KUp]
            PickNext -> [bind Vty.KDown]
            PickAccept -> [bind Vty.KEnter]
            PickAcceptNext -> [bind '\t']
            PickAcceptPrevious -> [bind Vty.KBackTab]
            PickClose -> [bind Vty.KEsc]
        say = \case
            English -> \case
                PickPrevious -> "previous"
                PickNext -> "next"
                PickAccept -> "fill in"
                PickAcceptNext -> "fill in and next field"
                PickAcceptPrevious -> "fill in and previous field"
                PickClose -> "close"
            Japanese -> \case
                PickPrevious -> "前へ"
                PickNext -> "次へ"
                PickAccept -> "入れる"
                PickAcceptNext -> "入れて次の欄"
                PickAcceptPrevious -> "入れて前の欄"
                PickClose -> "閉じる"


-- | 下部の案内の 1 行：キー（複数なら @/@ で区切る）と説明を並べる。
hintLine :: [([Binding], Text)] -> Text
hintLine = T.intercalate "   " . map (\(bs, d) -> T.intercalate "/" (nubOrd (map keyName bs)) <> " " <> d)


-- | 矢印のキーは記号で、それ以外は Brick の表記で示す。
keyName :: Binding -> Text
keyName b
    | b == bind Vty.KUp = "↑"
    | b == bind Vty.KDown = "↓"
    | b == bind Vty.KLeft = "←"
    | b == bind Vty.KRight = "→"
    | b == ctrl ' ' || b == ctrl '@' = "Ctrl+Space"
    | otherwise = ppBinding b
