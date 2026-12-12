{-# LANGUAGE TemplateHaskell #-}

-- | 文言：新しい帳簿の復旧コードの確認（9.8.5）。文言の正本は @messages/book/recovery/@ の JSON 定義。
module Interface.Catalog.Book.Recovery
    ( recoveryTitle
    , recoveryFieldLabel
    , recoveryPreface
    , recoveryMismatchText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Data.Text qualified as T

import Interface.Catalog.Language (Language, localeOf)
import Interface.Controller.Book.Recovery (RecoveryField (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/book/recovery"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


recoveryTitle :: Language -> Text
recoveryTitle lang = title (localeOf lang)


recoveryFieldLabel :: Language -> RecoveryField -> Text
recoveryFieldLabel lang = \case
    SixthWord -> fieldSixthWord (localeOf lang)
    NineteenthWord -> fieldNineteenthWord (localeOf lang)


-- | 注意書きと、24 語を 4 列に並べた表（上から下へ番号順）。
recoveryPreface :: Language -> [Text] -> [Text]
recoveryPreface lang ws = notes <> [mempty] <> grid
    where
        rows = 6
        cell i w = T.justifyLeft 18 ' ' (T.justifyRight 2 ' ' (T.show (i + 1)) <> ". " <> w)
        cells = zipWith cell [0 :: Int ..] ws
        grid = [T.concat [c | (j, c) <- zip [0 :: Int ..] cells, j `mod` rows == r] | r <- [0 .. rows - 1]]
        loc = localeOf lang
        notes = [prefaceWriteDown loc, prefaceLoseEveryDevice loc]


recoveryMismatchText :: Language -> Text
recoveryMismatchText lang = mismatch (localeOf lang)
