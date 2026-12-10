{- | PXP 1.0 Working Draft BLE advertisement authentication and decryption.

The operating-system BLE scanner supplies the service UUID and service-data
bytes. This module validates the PXP UUID, derives the advertisement key from
the QR secret, authenticates the 20-byte advertisement, and decrypts its
16-byte payload.
-}
module Hasskey.PXP.BLE
    ( BLEAdvertisement (..)
    , BLEAdvertisementError (..)
    , pxpBLEServiceUUID
    , decryptQRSessionAdvertisement
    )
where

import Data.ByteString (ByteString)
import Data.Text (Text)

import Data.Text qualified as T

import Hasskey.PXP.BLE.Internal
    ( BLEAdvertisement (..)
    , BLEAdvertisementError (..)
    , decryptAdvertisementWithSecret
    , pxpBLEServiceUUID
    )
import Hasskey.PXP.QR.Internal (QRSession, qrSessionSecret)


{- | Validate an OS-provided PXP BLE service-data record for this QR session.

BLE here proves proximity only, so this works whichever data channels the
QR declared (a WebSocket-only session still needs the advertisement for the
routing ID and PSK). It does not establish a BLE data channel.
-}
decryptQRSessionAdvertisement
    :: QRSession
    -> Text
    -> ByteString
    -> Either BLEAdvertisementError BLEAdvertisement
decryptQRSessionAdvertisement session serviceUUID serviceData
    | T.toLower serviceUUID /= pxpBLEServiceUUID =
        Left (UnsupportedServiceUUID serviceUUID)
    | otherwise = decryptAdvertisementWithSecret (qrSessionSecret session) serviceData
