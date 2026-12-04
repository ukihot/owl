{- | 画面の言語（設計書 11.7.2）。

画面に出す文字列は @Owl.Interface.Catalog.*@ にだけ置き、言語ごとの全域関数で引く。
翻訳の漏れは網羅性の警告（@-Wall@）になり、黙って別の言語に落ちない。
-}
module Owl.Interface.Catalog.Language
    ( Language (..)
    )
where


data Language = English | Japanese
    deriving stock (Bounded, Enum, Eq, Ord, Show)
