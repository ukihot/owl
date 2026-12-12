{-# LANGUAGE CPP #-}

{- | Receive a PXP service-data advertisement and pass it to the Haskell
authenticator. The OS-only scanner is a small C bridge (WinRT on Windows,
BlueZ over D-Bus on Linux); timeout, PXP decryption and every decision
remain in Haskell.

BLE is used here for proximity only. Scanning does not depend on whether the
QR declared the BLE data channel.
-}
module Hasskey.PXP.BLE.Scanner
    ( BLEScanError (..)
    , BLEAddressType (..)
    , BLEDevice (..)
    , ScannedAdvertisement (..)
    , scanPXPAdvertisement
    )
where

import Data.Int (Int32)
import Data.Word (Word32, Word64, Word8)

import Hasskey.PXP.BLE
    ( BLEAdvertisement
    , BLEAdvertisementError (..)
    , decryptQRSessionAdvertisement
    , pxpBLEServiceUUID
    )
import Hasskey.PXP.QR (QRSession)


#if defined(mingw32_HOST_OS) || defined(linux_HOST_OS)
import Control.Exception (SomeException, mask, throwIO, try)

import Data.ByteString qualified as BS
import Foreign.C.Types (CInt (..), CUInt (..))
import Foreign.Marshal.Alloc (alloca, allocaBytes)
import Foreign.Ptr (Ptr, castPtr, nullPtr)
import Foreign.Storable (peek, poke)
import GHC.Clock (getMonotonicTimeNSec)
#endif


-- | Failures while receiving or validating one PXP BLE advertisement.
data BLEScanError
    = BLEScanDurationOutOfRange Int
    | BLEScanTimedOut
    | BLEScannerCreationFailed Int32
    | BLEScannerOperationFailed Int32
    | BLEScannerStoppedUnexpectedly
    | {- | Stopping the OS scanner failed (HRESULT). The scan's own failure, if
      any, is kept; a found advertisement is discarded (fail closed).
      -}
      BLEScannerCleanupFailed Int32 (Maybe BLEScanError)
    | BLEScannerReturnedNullHandle
    | BLEScannerReturnedOversizedData Word32
    | BLEScannerReturnedUnknownAddressType Word8
    | BLEAdvertisementRejected BLEAdvertisementError
    | BLEScannerUnavailable
    deriving stock (Eq, Show)


-- | Bluetooth address kind reported by the OS for the advertiser.
data BLEAddressType
    = PublicAddress
    | RandomAddress
    | UnspecifiedAddress
    deriving stock (Eq, Show)


{- | The advertiser as the OS saw it, kept for a later BLE data channel
(L2CAP CoC, PXP 1.0 WD §6.1.2). Phones use resolvable random addresses, so
this is only valid for the current session.
-}
data BLEDevice = BLEDevice
    { bluetoothAddress :: !Word64
    , bluetoothAddressType :: !BLEAddressType
    }
    deriving stock (Eq, Show)


-- | An authenticated advertisement and the device that sent it.
data ScannedAdvertisement = ScannedAdvertisement
    { scannedAdvertisement :: !BLEAdvertisement
    , scannedDevice :: !BLEDevice
    }
    deriving stock (Eq, Show)


{- | Scan until the session's authenticated BLE advertisement arrives or the
timeout expires. A timeout is in milliseconds and must fit in a Word32.
-}
scanPXPAdvertisement
    :: QRSession
    -> Int
    -> IO (Either BLEScanError ScannedAdvertisement)
#if defined(mingw32_HOST_OS) || defined(linux_HOST_OS)
scanPXPAdvertisement session timeoutMilliseconds
    | timeoutMilliseconds <= 0
        || toInteger timeoutMilliseconds > toInteger (maxBound :: Word32) =
        pure (Left (BLEScanDurationOutOfRange timeoutMilliseconds))
    | otherwise = do
        startTime <- getMonotonicTimeNSec
        let
            deadline =
                startTime + fromIntegral timeoutMilliseconds * 1_000_000
        -- Creation and destruction run masked so that an asynchronous
        -- exception can neither leak the handle nor skip the join.
        mask $ \restore ->
            createScanner >>= \case
                Left scanError -> pure (Left scanError)
                Right scanner -> do
                    outcome <-
                        try (restore (scanUntilValid scanner session deadline))
                            :: IO (Either SomeException (Either BLEScanError ScannedAdvertisement))
                    cleanup <- hasskeyBLEScannerDestroy scanner
                    case outcome of
                        Left exception -> throwIO exception
                        Right result
                            | cleanup /= 0 ->
                                pure
                                    ( Left
                                        ( BLEScannerCleanupFailed
                                            (fromIntegral cleanup)
                                            (either Just (const Nothing) result)
                                        )
                                    )
                            | otherwise -> pure result
#else
scanPXPAdvertisement _ _ = pure (Left BLEScannerUnavailable)
#endif

#if defined(mingw32_HOST_OS) || defined(linux_HOST_OS)
createScanner :: IO (Either BLEScanError (Ptr ScannerHandle))
createScanner =
    alloca $ \scannerOut -> do
        poke scannerOut nullPtr
        result <- hasskeyBLEScannerCreate scannerOut
        if result == scannerUnavailableCode
            then pure (Left BLEScannerUnavailable)
            else if result /= 0
            then pure (Left (BLEScannerCreationFailed (fromIntegral result)))
            else do
                scanner <- peek scannerOut
                if scanner == nullPtr
                    then pure (Left BLEScannerReturnedNullHandle)
                    else pure (Right scanner)


scanUntilValid
    :: Ptr ScannerHandle
    -> QRSession
    -> Word64
    -> IO (Either BLEScanError ScannedAdvertisement)
scanUntilValid scanner session deadline = do
    now <- getMonotonicTimeNSec
    if now >= deadline
        then pure (Left BLEScanTimedOut)
        else do
            let
                remainingMilliseconds =
                    max 1 ((deadline - now + 999_999) `div` 1_000_000)
                waitMilliseconds =
                    fromIntegral (min 250 remainingMilliseconds) :: Word32
            nextAdvertisement scanner waitMilliseconds >>= \case
                Left scanError -> pure (Left scanError)
                Right Nothing -> scanUntilValid scanner session deadline
                Right (Just (serviceData, device)) ->
                    case decryptQRSessionAdvertisement
                        session
                        pxpBLEServiceUUID
                        serviceData of
                        Right advertisement ->
                            pure (Right (ScannedAdvertisement advertisement device))
                        -- Other devices' adverts are expected; keep scanning.
                        Left AuthenticationTagMismatch ->
                            scanUntilValid scanner session deadline
                        Left (AdvertisementTooShort _) ->
                            scanUntilValid scanner session deadline
                        Left (ReservedFlagsNonzero _) ->
                            scanUntilValid scanner session deadline
                        Left scanError ->
                            pure (Left (BLEAdvertisementRejected scanError))


{- | Largest service data after the UUID: one AD structure carries at most
254 bytes after its type byte, so 252 after a 16-bit UUID.
-}
serviceDataCapacity :: Int
serviceDataCapacity = 256


-- | The buffer is owned by Haskell for the whole call; C++ only copies into it.
nextAdvertisement
    :: Ptr ScannerHandle
    -> Word32
    -> IO (Either BLEScanError (Maybe (BS.ByteString, BLEDevice)))
nextAdvertisement scanner timeoutMilliseconds =
    allocaBytes serviceDataCapacity $ \buffer ->
        alloca $ \lengthOut ->
            alloca $ \addressOut ->
                alloca $ \addressTypeOut -> do
                    poke lengthOut 0
                    poke addressOut 0
                    poke addressTypeOut 0
                    result <-
                        hasskeyBLEScannerNext
                            scanner
                            (fromIntegral timeoutMilliseconds)
                            buffer
                            (fromIntegral serviceDataCapacity)
                            lengthOut
                            addressOut
                            addressTypeOut
                    case result of
                        1 -> do
                            serviceDataLength <- peek lengthOut
                            address <- peek addressOut
                            addressType <- peek addressTypeOut
                            if fromIntegral serviceDataLength > serviceDataCapacity
                                then pure (Left (BLEScannerReturnedOversizedData serviceDataLength))
                                else case toAddressType addressType of
                                    Nothing ->
                                        pure (Left (BLEScannerReturnedUnknownAddressType addressType))
                                    Just kind -> do
                                        bytes <-
                                            BS.packCStringLen
                                                (castPtr buffer, fromIntegral serviceDataLength)
                                        pure (Right (Just (bytes, BLEDevice address kind)))
                        2 -> pure (Right Nothing)
                        3 -> pure (Left BLEScannerStoppedUnexpectedly)
                        code
                            | code == scannerUnavailableCode ->
                                pure (Left BLEScannerUnavailable)
                        failureCode ->
                            pure (Left (BLEScannerOperationFailed (fromIntegral failureCode)))


-- | WinRT BluetoothAddressType: Public = 0, Random = 1, Unspecified = 2.
toAddressType :: Word8 -> Maybe BLEAddressType
toAddressType = \case
    0 -> Just PublicAddress
    1 -> Just RandomAddress
    2 -> Just UnspecifiedAddress
    _ -> Nothing


-- | The Linux bridge reports "no BlueZ / no powered adapter" with this
-- code (HASSKEY_BLE_UNAVAILABLE in cbits/linux_ble.h). The Windows bridge
-- never returns it.
scannerUnavailableCode :: CInt
scannerUnavailableCode = -1001


data ScannerHandle


foreign import ccall safe "hasskey_ble_scanner_create"
    hasskeyBLEScannerCreate :: Ptr (Ptr ScannerHandle) -> IO CInt

foreign import ccall safe "hasskey_ble_scanner_next"
    hasskeyBLEScannerNext
        :: Ptr ScannerHandle
        -> CUInt
        -> Ptr Word8
        -> Word32
        -> Ptr Word32
        -> Ptr Word64
        -> Ptr Word8
        -> IO CInt

foreign import ccall safe "hasskey_ble_scanner_destroy"
    hasskeyBLEScannerDestroy :: Ptr ScannerHandle -> IO CInt
#endif
