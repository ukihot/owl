-- | 文言：新しい帳簿の復旧コードの確認（9.8.5）。
module Owl.Interface.Catalog.Book.Recovery
    ( recoveryTitle
    , recoveryFieldLabel
    , recoveryPreface
    , recoveryMismatchText
    )
where

import Data.Text (Text)

import Data.Text qualified as T

import Owl.Interface.Catalog.Language (Language (..))
import Owl.Interface.Controller.Book.Recovery (RecoveryField (..))


recoveryTitle :: Language -> Text
recoveryTitle = \case
    English -> "Confirm the recovery code"
    Japanese -> "復旧コードの確認"


recoveryFieldLabel :: Language -> RecoveryField -> Text
recoveryFieldLabel = \case
    English -> \case
        SixthWord -> "Word 6"
        NineteenthWord -> "Word 19"
    Japanese -> \case
        SixthWord -> "6 番目の語"
        NineteenthWord -> "19 番目の語"


-- | 注意書きと、24 語を 4 列に並べた表（上から下へ番号順）。
recoveryPreface :: Language -> [Text] -> [Text]
recoveryPreface lang ws = notes lang <> [mempty] <> grid
    where
        rows = 6
        cell i w = T.justifyLeft 18 ' ' (T.justifyRight 2 ' ' (T.show (i + 1)) <> ". " <> w)
        cells = zipWith cell [0 :: Int ..] ws
        grid = [T.concat [c | (j, c) <- zip [0 :: Int ..] cells, j `mod` rows == r] | r <- [0 .. rows - 1]]
        notes = \case
            English ->
                [ "Write down these 24 words. OWL shows them only once and does not keep them."
                , "If you lose every device and this code, the book cannot be decrypted."
                ]
            Japanese ->
                [ "次の 24 語を書き留めてください。OWL はこの一度だけ示し、保存しません。"
                , "すべての端末とこのコードを失うと、帳簿を復号できません。"
                ]


recoveryMismatchText :: Language -> Text
recoveryMismatchText = \case
    English -> "The words do not match the recovery code. Check what you wrote down."
    Japanese -> "復旧コードの語と一致しません。書き留めたものを確かめてください。"
