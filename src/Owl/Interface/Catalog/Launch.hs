-- | 文言：起動の引数の誤り（UX-019）。オプションの名前は言語によらない。
module Owl.Interface.Catalog.Launch
    ( launchErrorText
    , usageText
    )
where

import Data.Text (Text)

import Data.Text qualified as T

import Owl.Interface.Catalog.Language (Language (..))
import Owl.Interface.Cli (LaunchError (..))


launchErrorText :: Language -> LaunchError -> Text
launchErrorText = \case
    English -> \case
        UnknownOption option -> "unknown option: " <> T.pack option
        MissingValue option -> T.pack option <> " needs an address such as 192.168.1.20:4433 or [2001:db8::1]:4433"
        ExtraArgument arg -> "only one book folder can be opened: " <> T.pack arg
        ConflictingOptions -> "--offline, --network-demo and --listen/--dial cannot be combined, and --listen is given once"
        BadAddress addr -> "not an address with a port, such as 192.168.1.20:4433 or [2001:db8::1]:4433: " <> addr
    Japanese -> \case
        UnknownOption option -> "知らないオプション：" <> T.pack option
        MissingValue option -> T.pack option <> " には 192.168.1.20:4433 や [2001:db8::1]:4433 のようなアドレスが必要です"
        ExtraArgument arg -> "開ける帳簿のフォルダは一つです：" <> T.pack arg
        ConflictingOptions -> "--offline・--network-demo・--listen/--dial は組み合わせられません。--listen は一度だけです"
        BadAddress addr -> "192.168.1.20:4433 や [2001:db8::1]:4433 のようなポート付きのアドレスではありません：" <> addr


usageText :: Language -> Text
usageText = \case
    English -> "usage: owl [--offline | --network-demo] [--listen ADDR] [--dial ADDR]... [BOOK_FOLDER]"
    Japanese -> "使い方：owl [--offline | --network-demo] [--listen アドレス] [--dial アドレス]... [帳簿のフォルダ]"
