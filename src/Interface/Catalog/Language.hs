{- | 画面の言語（設計書 11.7.2）。

画面に出す文字列は @messages/@ の JSON 定義にだけ置き、haraglide が生成する
型付きメッセージ関数で引く。翻訳の漏れ・余分なキー・パラメータの不一致は
生成時のエラーになり、黙って別の言語に落ちない。
-}
module Interface.Catalog.Language
    ( Language (..)
    , localeOf
    , languageOfLocale
    )
where

import Data.Maybe (fromMaybe)
import Haraglide.Locale (Locale, localeLanguage, mkLocale)


data Language = English | Japanese
    deriving stock (Bounded, Enum, Eq, Ord, Show)


-- | haraglide の生成関数に渡すロケール。言語決定は入口で一度だけ行う。
localeOf :: Language -> Locale
localeOf = \case
    English -> fromMaybe (error "en is a valid locale") (mkLocale "en")
    Japanese -> fromMaybe (error "ja is a valid locale") (mkLocale "ja")


-- | 解決済みロケールを画面の言語へ戻す（未知の言語は英語）。
languageOfLocale :: Locale -> Language
languageOfLocale locale = case localeLanguage locale of
    "ja" -> Japanese
    _ -> English
