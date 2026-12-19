{- | 招待コードの QR 表示（T8-04）。端末で読み取れるよう、静穏域付きで
上半分ブロックに2行ずつ詰める。色は 256 色キューブで固定し、
明暗どちらのテーマでも読める。
-}
module Infrastructure.QrCode (renderQrCode) where

import Codec.QRCode (encodeText, toMatrix)
import Codec.QRCode.Data.ErrorLevel (ErrorLevel (M))
import Codec.QRCode.Data.QRCodeOptions (defaultQRCodeOptions)
import Codec.QRCode.Data.TextEncoding (TextEncoding (Utf8WithoutECI))
import Data.Text (Text)

import Data.Text qualified as T


-- | QR シンボルを端末表示用テキストにする。長すぎて符号化できなければ 'Nothing'。
renderQrCode :: Text -> Maybe Text
renderQrCode payload = do
    image <- encodeText (defaultQRCodeOptions M) Utf8WithoutECI payload
    let
        matrix = toMatrix True False image
        size = length matrix
        quiet = 4
        width = size + quiet * 2
        cell x y
            | x < quiet || y < quiet || x >= quiet + size || y >= quiet + size = False
            | otherwise = matrix !! (y - quiet) !! (x - quiet)
        pair x y = case (cell x y, cell x (y + 1)) of
            (True, True) -> '\x2588'
            (True, False) -> '\x2580'
            (False, True) -> '\x2584'
            (False, False) -> ' '
        rows =
            [ T.pack [pair x y | x <- [0 .. width - 1]]
            | y <- [0, 2 .. width - 1]
            ]
    pure (T.intercalate "\n" rows)
