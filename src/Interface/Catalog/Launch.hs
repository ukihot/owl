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
    UnknownCommand command -> errorUnknownCommand locale (T.pack command)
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
    Evidence ->
        "owl evidence add FILE --electronic --date DATE --amount JPY --counterparty NAME | search [--date DATE | --from DATE --to DATE] [--amount JPY | --min JPY --max JPY] [--counterparty NAME] [--disk DIR] [--book DIR] | fetch ID [--from PEER] [--dial ADDR]... [--disk DIR] [--book DIR]"
    Storage ->
        "owl storage add local|external DIR | add nas DIR --server HOST --share NAME [--protocol smb|nfs] | add s3 --endpoint URL --bucket NAME [--region REGION] [--prefix PREFIX] | list | verify [--evidence ID] [--storage ID] [--disk DIR] | scan --storage ID --disk DIR [--force] | put --evidence ID --storage ID [--disk DIR] [--book DIR]"
    Compliance -> "owl compliance export --from DATE --to DATE --out NEW_DIR [--disk DIR] [--book DIR]"
    Cache -> "owl cache rebuild [--book DIR]"
    Serve -> "owl serve [--listen ADDR] [--dial ADDR]... [--book DIR]"
    Sync ->
        "owl sync start [--listen ADDR] [--dial ADDR]... [--book DIR] | stop [--book DIR] | status [--book DIR] | conflicts [--book DIR] | resolve --keep TIP --reason REASON [--book DIR] | quarantine [--discard ID [--force]] [--book DIR]"
    Explore -> "owl explore TEXT [--limit N] [--book DIR]"
    Trace -> "owl trace ID [--up | --down] [--book DIR]"
    Graph ->
        "owl graph ID [--depth N] [--limit N] [--up | --down] [--as-of DATE | --at TX] [--book DIR]"
    Explain ->
        "owl explain ID | balance ACCOUNT [--as-of DATE] | figure REPORT FIGURE-KEY [--book DIR]"
    Export ->
        "owl export journal|report [REPORT]|trace [ID]|all|inspection|hledger|advisor [blue-return|income-expense|consumption-tax|corporate-statements|account-breakdown|business-overview] [--format csv|json|text|hledger] [--out NEW_FILE] [--period YYYY-MM | --from DATE --to DATE] [--at TX] [--account ACCOUNT] [--counterparty CP] [--book DIR]"
    Check -> "owl check [--book DIR]"
    Unlock -> "owl unlock --force [--book DIR]"
    Backup -> "owl backup DEST [--book DIR] [--with-originals] | owl backup verify PATH"
    Restore -> "owl restore BACKUP DIR"
    Init ->
        "owl init DIR --name NAME --entity ENTITY --fy-start DATE --office-name NAME --office-address ADDRESS --office-opened-on DATE"
    Migrate -> "owl migrate --to 2 [--dry-run] [--book DIR]"
    Recover -> "owl peer recover [--book DIR]"
    RotateKeys -> "owl peer rotate-keys [--book DIR]"
    Actor ->
        "owl actor setup NAME [--passkey] [--label LABEL] [--require-approval] | invite NAME [--role owner|member] | invite --passkey-for ACTOR | join CODE [--label LABEL] | list | show [ACTOR] | role ACTOR owner|member | retire ACTOR --reason REASON | passkey revoke ACTOR LABEL --reason REASON | policy require|optional [--book DIR]"
    SignIn -> "owl signin [ACTOR] [--book DIR] | owl signout [--book DIR] | owl whoami [--book DIR]"
    Peer ->
        "owl peer invite [--listen ADDR] [--address ADDR] [--role owner|bookkeeper|viewer] [--book DIR] | join CODE [--book DIR] | list [--book DIR] | show [PEER] [--book DIR] | role PEER owner|bookkeeper|viewer [--book DIR] | revoke PEER --reason REASON [--book DIR]"
