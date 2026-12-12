-- | 文言：起動の引数の誤り（UX-019）。オプションの名前は言語によらない。
module Interface.Catalog.Launch
    ( launchErrorText
    , usageText
    , deviceUnusableText
    )
where

import Data.Text (Text)

import Data.Text qualified as T

import Interface.Catalog.Language (Language (..))
import Interface.Cli (Command (..), LaunchError (..))


launchErrorText :: Language -> LaunchError -> Text
launchErrorText = \case
    English -> \case
        UnknownOption option -> "unknown option: " <> T.pack option
        MissingValue option -> T.pack option <> " needs an address such as 192.168.1.20:4433 or [2001:db8::1]:4433"
        ExtraArgument arg -> "only one book folder can be opened: " <> T.pack arg
        ConflictingOptions -> "--offline, --network-demo and --listen/--dial cannot be combined, and --listen is given once"
        BadAddress addr -> "not an address with a port, such as 192.168.1.20:4433 or [2001:db8::1]:4433: " <> addr
        CommandUsage command -> "usage: " <> commandUsage command
    Japanese -> \case
        UnknownOption option -> "知らないオプション：" <> T.pack option
        MissingValue option -> T.pack option <> " には 192.168.1.20:4433 や [2001:db8::1]:4433 のようなアドレスが必要です"
        ExtraArgument arg -> "開ける帳簿のフォルダは一つです：" <> T.pack arg
        ConflictingOptions -> "--offline・--network-demo・--listen/--dial は組み合わせられません。--listen は一度だけです"
        BadAddress addr -> "192.168.1.20:4433 や [2001:db8::1]:4433 のようなポート付きのアドレスではありません：" <> addr
        CommandUsage command -> "使い方：" <> commandUsage command


usageText :: Language -> Text
usageText = \case
    English ->
        "usage: owl [--offline | --network-demo] [--listen ADDR] [--dial ADDR]... [BOOK_FOLDER]" <> commands
    Japanese -> "使い方：owl [--offline | --network-demo] [--listen アドレス] [--dial アドレス]... [帳簿のフォルダ]" <> commands
    where
        commands = T.concat ["\n       " <> commandUsage c | c <- [minBound .. maxBound]]


-- | この端末の Peer ID のファイルを読めない・作れない（9.9）。作り直すと他の端末から別の端末に見えるので、黙って作り直さない。
deviceUnusableText :: Language -> FilePath -> Text
deviceUnusableText = \case
    English -> \path ->
        "This device's id cannot be read or created: "
            <> T.pack path
            <> ". Check the file; it is not recreated silently."
    Japanese -> \path -> "この端末の ID を読めないか、作れません：" <> T.pack path <> "。ファイルを確かめてください（黙って作り直しません）。"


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
