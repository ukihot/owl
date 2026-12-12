{-# LANGUAGE TemplateHaskell #-}

{- | 文言：画面ごとの既定のキーと操作の説明（設計書 11.7）。下部の案内の書式も持つ。
文言の正本は @messages/keys/@ の JSON 定義。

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
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Data.Text qualified as T
import Graphics.Vty qualified as Vty

import Interface.Catalog.Language (Language, localeOf)
import Interface.Controller.Form (FormKey (..))
import Interface.Controller.Journal.JournalList (JournalKey (..))
import Interface.Controller.Keys (ScreenKeys (..))
import Interface.Controller.Master.Lookup (LookupKey (..))
import Interface.Controller.Master.MasterList (MasterKey (..), MasterTab (..))
import Interface.Controller.Preferences.Settings (SettingsKey (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/keys"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


masterKey :: Binding
masterKey = bind 'm'


journalKeys :: Language -> ScreenKeys JournalKey
journalKeys lang = ScreenKeys keys say
    where
        locale = localeOf lang
        keys = \case
            JournalPrevious -> [bind Vty.KUp]
            JournalNext -> [bind Vty.KDown]
            NewTransaction -> [bind 'n']
            ReverseSelected -> [bind 'r']
            OpenMasterFromJournal -> [masterKey]
            OpenSettings -> [bind 's']
            Quit -> [bind 'q', bind Vty.KEsc]
        say = \case
            JournalPrevious -> journalPrevious locale
            JournalNext -> journalNext locale
            NewTransaction -> journalNewTransaction locale
            ReverseSelected -> journalReverseSelected locale
            OpenMasterFromJournal -> journalMasterData locale
            OpenSettings -> journalSettings locale
            Quit -> journalQuit locale


settingsKeys :: Language -> ScreenKeys SettingsKey
settingsKeys lang = ScreenKeys keys say
    where
        locale = localeOf lang
        keys = \case
            SettingsPrevious -> [bind Vty.KUp]
            SettingsNext -> [bind Vty.KDown]
            ValuePrevious -> [bind Vty.KLeft]
            ValueNext -> [bind Vty.KRight]
            SaveSettings -> [bind Vty.KEnter]
            CancelSettings -> [bind Vty.KEsc]
            OpenMasterFromSettings -> [masterKey]
        say = \case
            SettingsPrevious -> settingsPrevious locale
            SettingsNext -> settingsNext locale
            ValuePrevious -> settingsPreviousValue locale
            ValueNext -> settingsNextValue locale
            SaveSettings -> settingsSave locale
            CancelSettings -> settingsCancel locale
            OpenMasterFromSettings -> settingsMasterDataDiscardChanges locale


{- | マスタ画面のキー。編集の操作はタブごとに使えるものだけを受け付け、案内にも出す
（仕訳辞書は未実装なので編集の操作を出さない）。
-}
masterKeys :: Language -> MasterTab -> ScreenKeys MasterKey
masterKeys lang tab = ScreenKeys keys say
    where
        locale = localeOf lang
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
            NextTab -> masterNextTab locale
            PreviousTab -> masterPreviousTab locale
            MasterPrevious -> masterPrevious locale
            MasterNext -> masterNext locale
            AddItem -> masterAdd locale
            EditItem -> masterChange locale
            ToggleItem
                | tab == OfficesTab -> masterToggleClose locale
                | otherwise -> masterToggleStopResume locale
            MakePrimary -> masterMakePrimary locale
            MoveItem -> masterMove locale
            AddSubItem -> masterAddSubAccount locale
            RequirementItem -> masterSubAccountRequired locale
            CloseMaster -> masterBack locale
            QuitFromMaster -> masterQuit locale


{- | 入力欄の画面のキー。@withLookup@ は選んだ欄がマスタの項目（科目・取引先・拠点）を受けるか。
そのときだけ、候補を選ぶ @↓@ とマスタを開く @Ctrl+Space@ を受け付ける（FR-MST-007）。
-}
formKeys :: Language -> Bool -> ScreenKeys FormKey
formKeys lang withLookup = ScreenKeys keys say
    where
        locale = localeOf lang
        keys = \case
            NextField -> [bind '\t']
            PreviousField -> [bind Vty.KBackTab]
            SubmitForm -> [bind Vty.KEnter]
            CancelForm -> [bind Vty.KEsc]
            ChooseSuggestion -> [bind Vty.KDown | withLookup]
            -- 端末によって Ctrl+Space は Ctrl+@ として届く
            BrowseMaster -> concat [[ctrl ' ', ctrl '@'] | withLookup]
        say = \case
            NextField -> formNextField locale
            PreviousField -> formPreviousField locale
            SubmitForm -> formSubmit locale
            CancelForm -> formCancel locale
            ChooseSuggestion -> formChooseSuggestion locale
            BrowseMaster -> formOpenMaster locale


-- | 候補・マスタの一覧から選ぶ（FR-MST-007）。
lookupKeys :: Language -> ScreenKeys LookupKey
lookupKeys lang = ScreenKeys keys say
    where
        locale = localeOf lang
        keys = \case
            PickPrevious -> [bind Vty.KUp]
            PickNext -> [bind Vty.KDown]
            PickAccept -> [bind Vty.KEnter]
            PickAcceptNext -> [bind '\t']
            PickAcceptPrevious -> [bind Vty.KBackTab]
            PickClose -> [bind Vty.KEsc]
        say = \case
            PickPrevious -> lookupPrevious locale
            PickNext -> lookupNext locale
            PickAccept -> lookupFillIn locale
            PickAcceptNext -> lookupFillInNextField locale
            PickAcceptPrevious -> lookupFillInPreviousField locale
            PickClose -> lookupClose locale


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
