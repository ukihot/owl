{- | コントローラー：設定の画面のキー操作を、利用者設定の変更にする。

選んだ行の値を、選択肢の中で前後に送る（端で反対の端に戻る）。保存は画面が決める。
-}
module Interface.Controller.Preferences.Settings
    ( SettingsRow (..)
    , SettingsKey (..)
    , Direction (..)
    , adjust
    , moveRow
    )
where

import Interface.Preferences (Preferences (..), pulseChoices)


data SettingsRow = LanguageRow | ThemeRow | PulseRow
    deriving stock (Bounded, Enum, Eq, Ord, Show)


-- | 設定の画面の操作（既定のキーと説明は 'Interface.Catalog.Keys'）。
data SettingsKey
    = SettingsPrevious
    | SettingsNext
    | ValuePrevious
    | ValueNext
    | SaveSettings
    | CancelSettings
    | SettingsHelp
    | OpenMasterFromSettings
    deriving stock (Bounded, Enum, Eq, Ord, Show)


data Direction = Previous | Next
    deriving stock (Eq, Show)


-- | 選んだ行の値を前後に送る。
adjust :: SettingsRow -> Direction -> Preferences -> Preferences
adjust row direction p = case row of
    LanguageRow -> p {prefLanguage = step [minBound .. maxBound] (prefLanguage p)}
    ThemeRow -> p {prefTheme = step [minBound .. maxBound] (prefTheme p)}
    PulseRow -> p {prefPulseSeconds = step pulseChoices (prefPulseSeconds p)}
    where
        step :: Eq a => [a] -> a -> a
        step choices current = case direction of
            Next -> after choices current
            Previous -> after (reverse choices) current
        -- 次の選択肢。最後なら最初に戻る。選択肢にない値なら最初の選択肢
        after choices current = case dropWhile (/= current) choices of
            _ : next : _ -> next
            _ -> case choices of
                first : _ -> first
                [] -> current


-- | 選ぶ行を上下に動かす（端で止まる）。
moveRow :: Direction -> SettingsRow -> SettingsRow
moveRow = \case
    Next -> \row -> if row == maxBound then row else succ row
    Previous -> \row -> if row == minBound then row else pred row
