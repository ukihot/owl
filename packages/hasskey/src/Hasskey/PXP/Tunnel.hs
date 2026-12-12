{- | The PXP 1.0 WD §6.1.1 WebSocket data channel through a tunnel service,
and the §6.2 handshake over it, from the client platform's side.

The BLE advertisement supplies the routing ID, the tunnel service and the
PSK salt; the QR secret supplies the tunnel ID and the PSK. TLS certificates
are validated against the OS store; nothing here falls back to plaintext.
-}
module Hasskey.PXP.Tunnel
    ( TunnelError (..)
    , Tunnel
    , tunnelServerDomain
    , tunnelConnectPath
    , tunnelPostHandshake
    , tunnelHandshakeHash
    , withTunnel
    , tunnelConnectionOptions
    , sendTunnelMessage
    , receiveTunnelMessage
    , transactCTAP
    , shutdownTunnel

      -- * Exchange machinery (also used by the tests)
    , transactCTAPWith
    , shutdownTunnelWith
    , UpgradeCapture
    , emptyUpgradeCapture
    , addUpgradeChunk
    , upgradeCaptureBytes
    , sanitizeTunnelErrorText
    )
where

import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Exception
    ( SomeAsyncException
    , SomeException
    , bracket
    , displayException
    , fromException
    , throwIO
    , try
    )
import Crypto.Error (CryptoFailable (..))
import Crypto.Hash (SHA256 (..), hashWith)
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.ByteArray (convert)
import Data.ByteString (ByteString)
import Data.Char (isControl)
import Data.Default (def)
import Data.Functor (void)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Data.Word (Word16, Word64, Word8)
import System.IO.Error (catchIOError, isEOFError)
import System.Timeout (timeout)

import Crypto.PubKey.ECC.ECDSA qualified as ECDSA
import Crypto.PubKey.ECC.P256 qualified as P256
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as BL
import Data.Text qualified as T
import Network.Connection qualified as TLS
import Network.WebSockets qualified as WS
import Network.WebSockets.Stream qualified as Stream

import Hasskey.PXP.BLE.Internal
    ( BLEAdvertisement (..)
    , KeyPurpose (..)
    , derivePXPKey
    )
import Hasskey.PXP.Noise
    ( Crypter
    , HandshakeHash
    , NoiseError
    , completeHandshake
    , decryptMessage
    , encryptMessage
    , initiateHandshake
    )
import Hasskey.PXP.QR.Internal (QRSession (..))


-- | Failures of the tunnel connection. Every one of them ends the session.
data TunnelError
    = UnknownTunnelServerDomain Word16
    | InvalidIdentityKey
    | TunnelTimedOut
    | TunnelSubprotocolRejected (Maybe ByteString)
    | TunnelUnexpectedTextFrame
    | TunnelHandshakeFailed NoiseError
    | TunnelMessageRejected NoiseError
    | {- | A network or TLS exception, as text. The text is truncated to
      200 characters with control characters blanked, but it is still
      exception text: it is not guaranteed free of session details (for
      example a connect path), so do not log it where secrets must not go.
      -}
      TunnelIOFailed String
    | TunnelUnexpectedMessage (Maybe Word8)
    | {- | More than 100 type-2 update messages arrived during one CTAP
      exchange; the exchange was abandoned.
      -}
      TunnelTooManyUpdates
    deriving stock (Eq, Show)


{- | An established, encrypted channel to the phone. Exchanges are
serialized by an internal lock, so concurrent 'transactCTAP' calls cannot
interleave messages or reuse a Noise counter; they queue instead. After
any 'TunnelError' (including a timeout) the tunnel must be discarded: the
counter state may no longer match the phone's.
-}
data Tunnel = Tunnel {
    tunnelConnection :: !WS.Connection
    , tunnelCrypter :: !(IORef Crypter)
    , tunnelLock :: !(MVar ())
    , tunnelPostHandshake :: !ByteString
    -- ^ The phone's first message: a CBOR map whose key 1 is its getInfo.
    , tunnelHandshakeHash :: !HandshakeHash
    -- ^ The Noise handshake hash (channel binding).
    }


{- | Map the advertised tunnel service identifier to a host name (§6.1.1).
Values below 256 are assigned; larger ones are derived by hashing.
-}
tunnelServerDomain :: Word16 -> Maybe Text
tunnelServerDomain encoded
    | encoded < 256 = case drop (fromIntegral encoded) assignedDomains of
        domain : _ -> Just domain
        [] -> Nothing
    | otherwise =
        let
            digest =
                convert
                    ( hashWith
                        SHA256
                        ( "caBLEv2 tunnel server domain"
                            <> BS.pack [fromIntegral encoded, fromIntegral (encoded `shiftR` 8), 0]
                        )
                    )
                    :: ByteString
            value = BS.foldr' (\byte acc -> (acc `shiftL` 8) .|. fromIntegral byte) 0 (BS.take 8 digest) :: Word64
            tld = case value .&. 3 of
                0 -> ".com"
                1 -> ".org"
                2 -> ".net"
                _ -> ".info"
        in
            Just ("cable." <> T.pack (base32 (value `shiftR` 2)) <> tld)
    where
        assignedDomains = ["cable.ua5v.com", "cable.auth.com"]
        base32 0 = []
        base32 v =
            BC.index "abcdefghijklmnopqrstuvwxyz234567" (fromIntegral (v .&. 31))
                : base32 (v `shiftR` 5)


-- | @/cable/connect/<routing ID>/<tunnel ID>@ in lower-case hex (§6.1.1).
tunnelConnectPath :: ByteString -> ByteString -> String
tunnelConnectPath routing tunnel =
    "/cable/connect/" <> hex routing <> "/" <> hex tunnel
    where
        hex = concatMap (\byte -> [digit (byte `shiftR` 4), digit (byte .&. 15)]) . BS.unpack
        digit nibble = BC.index "0123456789abcdef" (fromIntegral nibble)


{- | Connect to the tunnel the phone announced, run the handshake, read the
post-handshake message and run the action. The connection is closed when the
action returns or throws. Requires the threaded RTS (@-threaded@).

Connect and handshake each have a 30-second deadline. The tunnel domain is
derived from the advertisement, so this connects to a host chosen, within
the PXP algorithm, by whoever scanned the QR code.
-}
withTunnel
    :: QRSession
    -> BLEAdvertisement
    -> (Tunnel -> IO a)
    -> IO (Either TunnelError a)
withTunnel session advertisement action =
    case (tunnelServerDomain (tunnelServerDomainId advertisement), identityScalar) of
        (Nothing, _) -> pure (Left (UnknownTunnelServerDomain (tunnelServerDomainId advertisement)))
        (_, Nothing) -> pure (Left InvalidIdentityKey)
        (Just domain, Just identity) -> do
            ephemeral <- P256.scalarGenerate
            case initiateHandshake identity psk ephemeral of
                Left noiseError -> pure (Left (TunnelHandshakeFailed noiseError))
                Right (initialMessage, initiator) -> do
                    context <- TLS.initConnectionContext
                    let
                        params =
                            TLS.ConnectionParams {
                                TLS.connectionHostname = T.unpack domain
                                , TLS.connectionPort = 443
                                , TLS.connectionUseSecure = Just def
                                , TLS.connectionUseSocks = Nothing
                                }
                    withTimeout (guarded (TLS.connectTo context params)) >>= \case
                        Left failure -> pure (Left failure)
                        Right connection ->
                            bracket (pure connection) (void . guarded . TLS.connectionClose) $ \_ ->
                                establish connection domain initialMessage initiator >>= \case
                                    Left failure -> pure (Left failure)
                                    Right tunnel -> Right <$> action tunnel
    where
        identityScalar = case P256.scalarFromInteger (ECDSA.private_d (qrSessionPrivateKey session)) of
            CryptoPassed scalar -> Just scalar
            CryptoFailed _ -> Nothing
        secret = qrSessionSecret session
        psk = derivePXPKey PSKPurpose secret (advertisementPlaintext advertisement) 32
        tunnelId = derivePXPKey TunnelIDPurpose secret BS.empty 16
        path = tunnelConnectPath (routingId advertisement) tunnelId
        establish connection domain initialMessage initiator =
            withTimeout $ do
                opened <- either Left id <$> guarded (openWebSocket connection domain path)
                case opened of
                    Left failure -> pure (Left failure)
                    Right webSocket -> do
                        sent <- guarded (WS.sendBinaryData webSocket initialMessage)
                        response <- either (pure . Left) (const (receiveBinary webSocket)) sent
                        case response >>= firstLeft TunnelHandshakeFailed . completeHandshake initiator of
                            Left failure -> pure (Left failure)
                            Right (crypter, handshakeHash) ->
                                receiveBinary webSocket >>= \case
                                    Left failure -> pure (Left failure)
                                    Right sealed -> case decryptMessage crypter sealed of
                                        Left noiseError -> pure (Left (TunnelMessageRejected noiseError))
                                        Right (postHandshake, crypter') -> do
                                            crypterRef <- newIORef crypter'
                                            lock <- newMVar ()
                                            pure
                                                ( Right
                                                    Tunnel {
                                                        tunnelConnection = webSocket
                                                        , tunnelCrypter = crypterRef
                                                        , tunnelLock = lock
                                                        , tunnelPostHandshake = postHandshake
                                                        , tunnelHandshakeHash = handshakeHash
                                                        }
                                                )


{- | Encrypt and send one message. The first byte is the message type
(§6.2). Serialized with every other exchange on this tunnel.
-}
sendTunnelMessage :: Tunnel -> ByteString -> IO (Either TunnelError ())
sendTunnelMessage tunnel message =
    withMVar (tunnelLock tunnel) (const (sendMessageUnlocked tunnel message))


sendMessageUnlocked :: Tunnel -> ByteString -> IO (Either TunnelError ())
sendMessageUnlocked tunnel message = do
    crypter <- readIORef (tunnelCrypter tunnel)
    case encryptMessage crypter message of
        Left noiseError -> pure (Left (TunnelMessageRejected noiseError))
        Right (sealed, crypter') -> do
            writeIORef (tunnelCrypter tunnel) crypter'
            guarded (WS.sendBinaryData (tunnelConnection tunnel) sealed)


{- | Receive and decrypt one message. Blocks until the phone sends.
Serialized with every other exchange on this tunnel; prefer
'transactCTAP', which also has a deadline.
-}
receiveTunnelMessage :: Tunnel -> IO (Either TunnelError ByteString)
receiveTunnelMessage tunnel =
    withMVar (tunnelLock tunnel) (const (receiveMessageUnlocked tunnel))


receiveMessageUnlocked :: Tunnel -> IO (Either TunnelError ByteString)
receiveMessageUnlocked tunnel =
    receiveBinary (tunnelConnection tunnel) >>= \case
        Left failure -> pure (Left failure)
        Right sealed -> do
            crypter <- readIORef (tunnelCrypter tunnel)
            case decryptMessage crypter sealed of
                Left noiseError -> pure (Left (TunnelMessageRejected noiseError))
                Right (message, crypter') -> do
                    writeIORef (tunnelCrypter tunnel) crypter'
                    pure (Right message)


{- | Send one CTAP request (command byte and CBOR) as a type-1 message and
return the response (status byte and CBOR). Update messages (type 2) that
arrive meanwhile are skipped, at most 100 of them; anything else ends the
exchange. The whole exchange, sending included, has a 30-second deadline
('TunnelTimedOut'), and concurrent exchanges on one tunnel are serialized
so Noise counters cannot be reused.
-}
transactCTAP :: Tunnel -> ByteString -> IO (Either TunnelError ByteString)
transactCTAP tunnel =
    transactCTAPWith
        (tunnelLock tunnel)
        tunnelStepTimeoutMicros
        (sendMessageUnlocked tunnel)
        (receiveMessageUnlocked tunnel)


{- | 'transactCTAP' over explicit send/receive actions, a lock and a
deadline in microseconds. The lock is held for the whole exchange.
-}
transactCTAPWith
    :: MVar ()
    -> Int
    -> (ByteString -> IO (Either TunnelError ()))
    -> IO (Either TunnelError ByteString)
    -> ByteString
    -> IO (Either TunnelError ByteString)
transactCTAPWith lock timeoutMicros send receive request =
    withMVar lock $ \() ->
        withTimeoutMicros timeoutMicros $
            send (BS.cons 1 request) >>= \case
                Left failure -> pure (Left failure)
                Right () -> awaitResponse (0 :: Int)
    where
        awaitResponse updates =
            receive >>= \case
                Left failure -> pure (Left failure)
                Right message -> case BS.uncons message of
                    Just (1, response) -> pure (Right response)
                    Just (2, _)
                        | updates >= maxUpdateMessages ->
                            pure (Left TunnelTooManyUpdates)
                        | otherwise -> awaitResponse (updates + 1)
                    other -> pure (Left (TunnelUnexpectedMessage (fst <$> other)))


-- | Type-2 updates tolerated during one CTAP exchange.
maxUpdateMessages :: Int
maxUpdateMessages = 100


{- | Type-0 shutdown message (§6.2); only the client platform sends it.
Serialized like 'transactCTAP' and bounded by the same 30-second deadline.
-}
shutdownTunnel :: Tunnel -> IO (Either TunnelError ())
shutdownTunnel tunnel =
    shutdownTunnelWith
        (tunnelLock tunnel)
        tunnelStepTimeoutMicros
        (sendMessageUnlocked tunnel)


-- | 'shutdownTunnel' over an explicit send action, lock and deadline.
shutdownTunnelWith
    :: MVar ()
    -> Int
    -> (ByteString -> IO (Either TunnelError ()))
    -> IO (Either TunnelError ())
shutdownTunnelWith lock timeoutMicros send =
    withMVar lock $ \() ->
        withTimeoutMicros timeoutMicros (send (BS.singleton 0))


{- | HTTP upgrade with the @fido.cable@ subprotocol. websockets does not
expose the response headers, so the bytes read during the upgrade are kept
and the selected subprotocol is checked here (§6.1.1: it must match).
-}

{- | WebSocket options with bounded frames and messages: 256 KiB each. The
largest legitimate tunnel message is a CTAP response or the phone's
post-handshake getInfo, both far below that; the bound stops a hostile or
broken tunnel service (or phone) from making this process buffer without
limit. The defaults are unlimited, so they must not be used as-is.
-}
tunnelConnectionOptions :: WS.ConnectionOptions
tunnelConnectionOptions =
    WS.defaultConnectionOptions {
        WS.connectionFramePayloadSizeLimit = WS.SizeLimit maxTunnelMessageBytes
        , WS.connectionMessageDataSizeLimit = WS.SizeLimit maxTunnelMessageBytes
        }


maxTunnelMessageBytes :: Num a => a
maxTunnelMessageBytes = 262_144


{- | Bytes read during the HTTP upgrade, kept only to check the selected
subprotocol. Chunks are accumulated as a list (joined once at the end, so
many small chunks cost linear time and memory) up to 16 KiB; beyond that
the capture is discarded whole and the upgrade is rejected, rather than
truncating a header block into something that might still parse. Note
this bounds hasskey's copy; the websockets library buffers the upgrade
response internally, and the handshake deadline bounds how long that can
go on.
-}
data UpgradeCapture
    = UpgradeCapture !Int [ByteString]
    | UpgradeCaptureOverflow


emptyUpgradeCapture :: UpgradeCapture
emptyUpgradeCapture = UpgradeCapture 0 []


addUpgradeChunk :: UpgradeCapture -> ByteString -> UpgradeCapture
addUpgradeChunk UpgradeCaptureOverflow _ = UpgradeCaptureOverflow
addUpgradeChunk (UpgradeCapture total chunks) chunk
    | total + BS.length chunk > maxUpgradeCaptureBytes = UpgradeCaptureOverflow
    | otherwise = UpgradeCapture (total + BS.length chunk) (chunk : chunks)


upgradeCaptureBytes :: UpgradeCapture -> Maybe ByteString
upgradeCaptureBytes UpgradeCaptureOverflow = Nothing
upgradeCaptureBytes (UpgradeCapture _ chunks) = Just (BS.concat (reverse chunks))


maxUpgradeCaptureBytes :: Int
maxUpgradeCaptureBytes = 16_384


openWebSocket :: TLS.Connection -> Text -> String -> IO (Either TunnelError WS.Connection)
openWebSocket connection domain path = do
    captured <- newIORef (Just emptyUpgradeCapture)
    stream <-
        Stream.makeStream
            ( do
                chunk <-
                    catchIOError
                        (Just <$> TLS.connectionGetChunk connection)
                        (\e -> if isEOFError e then pure Nothing else ioError e)
                case chunk of
                    Just bytes ->
                        atomicModifyIORef'
                            captured
                            (\seen -> (flip addUpgradeChunk bytes <$> seen, ()))
                    Nothing -> pure ()
                pure chunk
            )
            (maybe (pure ()) (TLS.connectionPut connection . BL.toStrict))
    webSocket <-
        WS.newClientConnection
            stream
            (T.unpack domain)
            path
            tunnelConnectionOptions
            [("Sec-WebSocket-Protocol", "fido.cable")]
    responseCapture <- readIORef captured
    writeIORef captured Nothing
    pure $ case selectedSubprotocol =<< (upgradeCaptureBytes =<< responseCapture) of
        Just "fido.cable" -> Right webSocket
        other -> Left (TunnelSubprotocolRejected other)


selectedSubprotocol :: ByteString -> Maybe ByteString
selectedSubprotocol response =
    let
        (headerBlock, _) = BS.breakSubstring "\r\n\r\n" response
        headerLines = drop 1 (BC.lines (BC.filter (/= '\r') headerBlock))
        field line =
            let
                (name, value) = BC.break (== ':') line
            in
                if BC.map toLowerAscii name == "sec-websocket-protocol"
                    then Just (BC.strip (BS.drop 1 value))
                    else Nothing
    in
        case [value | Just value <- map field headerLines] of
            [value] -> Just value
            _ -> Nothing
    where
        toLowerAscii c = if c >= 'A' && c <= 'Z' then toEnum (fromEnum c + 32) else c


-- | §6.1.1: only binary frames are permitted.
receiveBinary :: WS.Connection -> IO (Either TunnelError ByteString)
receiveBinary webSocket =
    guarded (WS.receiveDataMessage webSocket) >>= \case
        Left failure -> pure (Left failure)
        Right (WS.Binary bytes) -> pure (Right (BL.toStrict bytes))
        Right (WS.Text _ _) -> pure (Left TunnelUnexpectedTextFrame)


-- | Deadline for connect, handshake, one CTAP exchange and shutdown.
tunnelStepTimeoutMicros :: Int
tunnelStepTimeoutMicros = 30_000_000


withTimeout :: IO (Either TunnelError a) -> IO (Either TunnelError a)
withTimeout = withTimeoutMicros tunnelStepTimeoutMicros


withTimeoutMicros :: Int -> IO (Either TunnelError a) -> IO (Either TunnelError a)
withTimeoutMicros micros =
    fmap (maybe (Left TunnelTimedOut) id) . timeout micros


{- | Turn synchronous network and TLS exceptions into values; never swallow
asynchronous ones.
-}
guarded :: IO a -> IO (Either TunnelError a)
guarded io =
    try io >>= \case
        Right value -> pure (Right value)
        Left (exception :: SomeException)
            | Just (_ :: SomeAsyncException) <- fromException exception -> throwIO exception
            | otherwise ->
                pure (Left (TunnelIOFailed (sanitizeTunnelErrorText (displayException exception))))


{- | Make exception text safe to carry in an error value: at most 200
characters, control characters blanked. This bounds and defangs the text;
it does not classify it, so session details an exception happened to
include (a connect path, say) may still be present in truncated form.
-}
sanitizeTunnelErrorText :: String -> String
sanitizeTunnelErrorText =
    take 200 . map (\c -> if isControl c then ' ' else c)


firstLeft :: (e -> e') -> Either e a -> Either e' a
firstLeft f = either (Left . f) Right
