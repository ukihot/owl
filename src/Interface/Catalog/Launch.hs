{-# LANGUAGE TemplateHaskell #-}

{- | 文言：起動の引数の誤り（UX-019）。オプションの名前は言語によらない。
文言の正本は @messages/launch/@ の JSON 定義。
-}
module Interface.Catalog.Launch
    ( launchErrorText
    , usageText
    , deviceUnusableText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Data.Text qualified as T

import Interface.Catalog.Language (Language, localeOf)
import Interface.Cli (Command (..), LaunchError (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/launch"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


launchErrorText :: Language -> LaunchError -> Text
launchErrorText lang = \case
    UnknownOption option -> errorUnknownOption locale (T.pack option)
    MissingValue option -> errorMissingValue locale (T.pack option)
    ExtraArgument arg -> errorExtraArgument locale (T.pack arg)
    ConflictingOptions -> errorConflictingOptions locale
    BadAddress addr -> errorBadAddress locale addr
    CommandUsage command -> errorCommandUsage locale (commandUsage command)
    where
        locale = localeOf lang


usageText :: Language -> Text
usageText lang = usageHeading locale <> commands
    where
        locale = localeOf lang
        commands = T.concat ["\n       " <> commandUsage c | c <- [minBound .. maxBound]]


-- | この端末の Peer ID のファイルを読めない・作れない（9.9）。作り直すと他の端末から別の端末に見えるので、黙って作り直さない。
deviceUnusableText :: Language -> FilePath -> Text
deviceUnusableText lang path = deviceUnusable (localeOf lang) (T.pack path)


-- | サブコマンドの書き方（語とオプションは言語によらない）。
commandUsage :: Command -> Text
commandUsage = \case
    Check -> "owl check [--book DIR]"
    Unlock -> "owl unlock --force [--book DIR]"
    Backup -> "owl backup DEST [--book DIR] [--with-originals] | owl backup verify PATH"
    Restore -> "owl restore BACKUP DIR"
    Init ->
        "owl init DIR --name NAME --entity ENTITY --fy-start DATE --office-name NAME --office-address ADDRESS --office-opened-on DATE"
    Migrate -> "owl migrate --to 2 [--dry-run] [--book DIR]"
    Recover -> "owl peer recover [--book DIR]"
    RotateKeys -> "owl peer rotate-keys [--book DIR]"
