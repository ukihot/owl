{-# LANGUAGE CPP #-}

{- | Terminal rendering for generated PXP FIDO URIs.

Every cell sets both colours explicitly (256-colour cube 16 = black,
231 = white; the cube is not remapped by terminal themes), so the symbol
reads the same on light and dark themes. Each text row carries two module
rows through the upper half block.
-}
module Hasskey.PXP.QR.Terminal
    ( QRRenderError (..)
    , renderQRSession
    , putQRSession
    )
where

import Codec.QRCode
    ( encodeText
    , toMatrix
    )
import Codec.QRCode.Data.ErrorLevel (ErrorLevel (M))
import Codec.QRCode.Data.QRCodeOptions (defaultQRCodeOptions)
import Codec.QRCode.Data.QRImage (QRImage)
import Codec.QRCode.Data.TextEncoding (TextEncoding (Iso8859_1))
import Data.Text (Text)
import System.IO (hFlush, stdout)

import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Hasskey.PXP.QR (QRSession, qrSessionUri)


#if defined(mingw32_HOST_OS)
import Control.Exception (IOException, finally, try)
import Data.Bits ((.|.))
import System.Win32.Console
    ( eNABLE_VIRTUAL_TERMINAL_PROCESSING
    , getConsoleMode
    , getConsoleOutputCP
    , setConsoleMode
    , setConsoleOutputCP
    )
import System.Win32.Types (DWORD, withHandleToHANDLE)
#endif


-- | Failure to encode or show the FIDO URI as a QR symbol.
data QRRenderError
    = QRDataTooLong
    | {- | The console cannot interpret colour escapes, so the symbol would
      be unreadable; nothing was written.
      -}
      QRTerminalColorsUnavailable
    deriving stock (Eq, Show)


{- | Render a session URI as a QR symbol with a four-module quiet zone, using
explicit ANSI 256-colour escapes. Write the result with 'putQRSession'.
-}
renderQRSession :: QRSession -> Either QRRenderError Text
renderQRSession session =
    case encodeText (defaultQRCodeOptions M) Iso8859_1 (qrSessionUri session) of
        Nothing -> Left QRDataTooLong
        Just image -> Right (renderImage image)


{- | Write the rendered symbol to standard output as UTF-8. On a Windows
console this enables VT processing and the UTF-8 code page for the write and
restores both afterwards (the drawn symbol stays on screen).
-}
putQRSession :: QRSession -> IO (Either QRRenderError ())
putQRSession session =
    case renderQRSession session of
        Left renderError -> pure (Left renderError)
        Right image -> withColourConsole (writeUtf8 image)


writeUtf8 :: Text -> IO ()
writeUtf8 text = do
    hFlush stdout
    BS.hPut stdout (TE.encodeUtf8 text)
    hFlush stdout


withColourConsole :: IO () -> IO (Either QRRenderError ())
#if defined(mingw32_HOST_OS)
withColourConsole action =
    withHandleToHANDLE stdout $ \console ->
        (try (getConsoleMode console) :: IO (Either IOException DWORD)) >>= \case
            -- Not a console (a pipe, a file or mintty): escapes pass through.
            Left _ -> Right <$> action
            Right mode -> do
                enabled <-
                    try (setConsoleMode console (mode .|. eNABLE_VIRTUAL_TERMINAL_PROCESSING))
                        :: IO (Either IOException ())
                case enabled of
                    Left _ -> pure (Left QRTerminalColorsUnavailable)
                    Right () -> do
                        codePage <- getConsoleOutputCP
                        ( do
                                setConsoleOutputCP 65001
                                Right <$> action
                            )
                            `finally` (setConsoleOutputCP codePage *> setConsoleMode console mode)
#else
withColourConsole action = Right <$> action
#endif


renderImage :: QRImage -> Text
renderImage image =
    let
        matrix = toMatrix True False image :: [[Bool]]
        width = length matrix + 8
        quietRows = replicate 4 (replicate width False)
        rows = quietRows <> map (\row -> replicate 4 False <> row <> replicate 4 False) matrix <> quietRows
    in
        T.concat (map renderPair (pairs width rows))


-- | Pair module rows; an odd last row is paired with a light row.
pairs :: Int -> [[Bool]] -> [([Bool], [Bool])]
pairs width = \case
    top : bottom : rest -> (top, bottom) : pairs width rest
    [top] -> [(top, replicate width False)]
    [] -> []


renderPair :: ([Bool], [Bool]) -> Text
renderPair (top, bottom) =
    T.concat (zipWith renderCell top bottom) <> "\ESC[0m\n"


renderCell :: Bool -> Bool -> Text
renderCell top bottom =
    "\ESC[38;5;" <> colour top <> "m\ESC[48;5;" <> colour bottom <> "m\x2580"
    where
        colour dark = if dark then "16" else "231"
