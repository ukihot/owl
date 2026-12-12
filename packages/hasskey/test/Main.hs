module Main (main) where

import Codec.CBOR.Term (Term (..), encodeTerm)
import Codec.CBOR.Write (toStrictByteString)
import Codec.QRCode (encodeText, toMatrix)
import Codec.QRCode.Data.ErrorLevel (ErrorLevel (M))
import Codec.QRCode.Data.QRCodeOptions (defaultQRCodeOptions)
import Codec.QRCode.Data.TextEncoding (TextEncoding (Iso8859_1))
import Control.Concurrent
    ( forkIO
    , newEmptyMVar
    , newMVar
    , putMVar
    , readMVar
    , takeMVar
    , threadDelay
    )
import Control.Exception (finally)
import Control.Monad (unless)
import Crypto.Error (CryptoFailable (..))
import Crypto.Hash (SHA256 (..), hashWith)
import Crypto.PubKey.ECC.Types
    ( Curve
    , CurveName (SEC_p256r1)
    , Point (..)
    , getCurveByName
    )
import Crypto.Random (getRandomBytes)
import Data.ByteArray (convert)
import Data.Foldable (traverse_)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Word (Word64, Word8)
import System.Directory
    ( createDirectory
    , createDirectoryIfMissing
    , getTemporaryDirectory
    , removeDirectoryRecursive
    )
import System.FilePath (takeDirectory, (</>))
import Test.QuickCheck
    ( Args (maxSuccess)
    , Gen
    , Property
    , arbitrary
    , chooseInt
    , forAll
    , isSuccess
    , quickCheckWithResult
    , stdArgs
    , vectorOf
    , (===)
    )

import Crypto.PubKey.ECC.ECDSA qualified as ECDSA
import Crypto.PubKey.ECC.P256 qualified as P256
import Crypto.PubKey.ECC.Prim qualified as ECC
import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Network.WebSockets qualified as WS

import Hasskey.PXP.QR
import Hasskey.PXP.QR.Internal (QRSession (..), QRTransportPolicy (..))
import Hasskey.PXP.QR.Terminal (QRRenderError (..), renderQRSession)
import Test.CBORReference (CBORValue (..), decodeCBOR)

import Hasskey qualified as Hasskey
import Hasskey.CTAP qualified as CTAP
import Hasskey.PXP.BLE qualified as BLE
import Hasskey.PXP.BLE.Internal qualified as BLEInternal
import Hasskey.PXP.Noise qualified as Noise
import Hasskey.PXP.Tunnel qualified as Tunnel
import Hasskey.Realm qualified as Realm
import Hasskey.WebAuthn qualified as WebAuthn


main :: IO ()
main = do
    qrTests
    bleTests
    tunnelTests
    noiseTests
    realmTests
    ctapTests
    webAuthnTests
    evidenceTests
    securityTests


qrTests :: IO ()
qrTests = do
    run "PXP QR 5.1: exact prefix and one-byte encoding" $
        encodeFidoUri (BS.singleton 1) == "FIDO:/001"
    run "PXP QR 5.1: seven-byte zero block uses 17 decimal digits" $
        digitEncode (BS.replicate 7 0) == T.replicate 17 "0"
    run "PXP QR 5.1: six-byte maximum uses the 15-digit remainder" $
        digitEncode (BS.replicate 6 255) == "281474976710655"
    run "PXP QR 5.1: seven-byte maximum fits the 17-digit block" $
        digitEncode (BS.replicate 7 255) == "72057594037927935"
    run "PXP QR 5.1: round trips block and remainder boundaries" $
        all roundTrips [0 .. 64]
    runProperty "PXP QR 5.1: digit encoding round-trips arbitrary byte strings" $
        forAll arbitraryBytes $ \bytes ->
            digitDecode (digitEncode bytes) === Right bytes
    run "PXP QR 5.1: rejects a URI with the wrong scheme" $
        decodeFidoUri "fido:/001" == Left InvalidScheme
    run "PXP QR 5.1: rejects non-decimal digit data" $
        digitDecode "00x" == Left InvalidDigit
    run "PXP QR 5.1: rejects an unsupported remainder width" $
        digitDecode "01" == Left (InvalidRemainderLength 2)
    run "PXP QR 5.1: rejects a block above the 56-bit limit" $
        digitDecode "72057594037927936" == Left BlockValueOutOfRange
    run "PXP QR 5.1: rejects a remainder above its byte-width limit" $
        digitDecode "256" == Left RemainderValueOutOfRange
    run "PXP §5.3.1: serializes QR data with canonical CBOR fields" $
        encodeQRPayload basePoint (BS.replicate 16 0x11) 1 GetAssertion webSocketOnly
            == Right qrPayloadVector
    run "PXP §5.3.1: encodes the timestamp in shortest form" $
        encodeQRPayload basePoint (BS.replicate 16 0x11) 65536 GetAssertion webSocketOnly
            == Right qrPayloadWideVector
    run "PXP §5.3.1: encodes full-width unsigned values" $
        encodeQRPayload basePoint (BS.replicate 16 0x11) maxBound GetAssertion webSocketOnly
            == Right qrPayloadMaxWordVector
    run "PXP §5.3.1: rejects an invalid P-256 point" $
        encodeQRPayload PointO (BS.replicate 16 0x11) 1 GetAssertion webSocketOnly
            == Left InvalidPublicKey
    run "PXP §5.3.1: rejects a QR secret with the wrong length" $
        encodeQRPayload basePoint (BS.replicate 15 0x11) 1 GetAssertion webSocketOnly
            == Left (InvalidQRSecretLength 15)
    run "PXP §6.1.2: does not declare BLE while the L2CAP data channel is missing" $
        case mkQRConfig GetAssertion (BLEChannel :| []) of
            Left (QRChannelNotImplemented BLEChannel) -> True
            _ -> False
    run "PXP §6.1.2: does not declare BLE alongside WebSockets either" $
        case mkQRConfig GetAssertion (WebSocketChannel :| [BLEChannel]) of
            Left (QRChannelNotImplemented BLEChannel) -> True
            _ -> False
    run "PXP §5.3.1: refuses to encode a BLE declaration directly" $
        encodeQRPayload basePoint (BS.replicate 16 0x11) 1 GetAssertion (BLEChannel :| [])
            == Left (QRChannelNotImplemented BLEChannel)
    run "PXP §5.3.1: rejects duplicate transport channels" $
        case mkQRConfig GetAssertion (WebSocketChannel :| [WebSocketChannel]) of
            Left DuplicateQRChannel -> True
            _ -> False
    qrConfig <-
        either (ioError . userError . show) pure (mkQRConfig MakeCredential webSocketOnly)
    session <- either (ioError . userError . show) pure =<< generateQRSession qrConfig
    run "PXP §5.3.1: generated request is a decodable FIDO URI declaring WebSockets" $
        case decodeFidoUri (qrSessionUri session) of
            Right payload ->
                generatedPayloadIsValid (qrSessionUri session) payload
                    && qrSessionAllowsChannel session WebSocketChannel
                    && not (qrSessionAllowsChannel session BLEChannel)
            Left _ -> False
    run "QR terminal output: every cell has explicit colours and decodes to the symbol" $
        case (renderQRSession session, expectedModules (qrSessionUri session)) of
            (Right image, Just expected) -> renderedModules image == Just expected
            _ -> False
    run "QR terminal output: uses only fixed black (16) and white (231)" $
        either (const False) (all (`elem` ["16", "231"]) . colourCodes) (renderQRSession session)
    run "QR terminal output: resets attributes at the end of every line" $
        either
            (const False)
            (\image -> not (null (T.lines image)) && all (T.isSuffixOf "\ESC[0m") (T.lines image))
            (renderQRSession session)
    run "QR terminal output: QRRenderError keeps the colour failure distinct" $
        QRTerminalColorsUnavailable /= QRDataTooLong
    run "Chromium caBLE v2: key 5 MakeCredential is a CBOR text string" $
        encodeQRPayload basePoint (BS.replicate 16 0x11) 1 MakeCredential webSocketOnly
            == Right qrPayloadMakeCredentialVector
    run "Chromium caBLE v2: independent CBOR decoder reads the expected QR map" $
        decodeCBOR qrPayloadVector == Right (expectedQRMap "ga" [0])
    run "Chromium caBLE v2: independent CBOR decoder reads the MakeCredential map" $
        decodeCBOR qrPayloadMakeCredentialVector == Right (expectedQRMap "mc" [0])


bleTests :: IO ()
bleTests = do
    run "PXP §5.4.1: records the standard BLE service UUID" $
        BLE.pxpBLEServiceUUID == "0000fff9-0000-1000-8000-00805f9b34fb"
    run "PXP §5.4.1: rejects an advertisement with a different service UUID" $
        BLE.decryptQRSessionAdvertisement
            vectorSession
            "00000000-0000-0000-0000-000000000000"
            advertVector
            == Left (BLE.UnsupportedServiceUUID "00000000-0000-0000-0000-000000000000")
    run "PXP §5.4.1: a WebSocket-only session still decrypts the proximity advertisement" $
        BLE.decryptQRSessionAdvertisement vectorSession BLE.pxpBLEServiceUUID advertVector
            == Right (expectedAdvertisement BS.empty)
    run "PXP §5.4.1: accepts an upper-case service UUID" $
        BLE.decryptQRSessionAdvertisement
            vectorSession
            (T.toUpper BLE.pxpBLEServiceUUID)
            advertVector
            == Right (expectedAdvertisement BS.empty)
    run "PXP §5.4.1: decrypts an independently generated BLE advertisement vector" $
        BLEInternal.decryptAdvertisementWithSecret (BS.pack [0 .. 15]) advertVector
            == Right (expectedAdvertisement BS.empty)
    run "PXP §5.4.1: keeps the advertisement suffix after the first 20 bytes" $
        BLEInternal.decryptAdvertisementWithSecret
            (BS.pack [0 .. 15])
            (advertVector <> hexBytes "a10119c0de")
            == Right (expectedAdvertisement (hexBytes "a10119c0de"))
    run "PXP §6.2: keeps the 16-byte plaintext for the PSK salt" $
        fmap
            BLEInternal.advertisementPlaintext
            (BLEInternal.decryptAdvertisementWithSecret (BS.pack [0 .. 15]) advertVector)
            == Right advertPlaintext
    run "PXP §5.4.1: rejects an invalid BLE advertisement authenticator" $
        BLEInternal.decryptAdvertisementWithSecret
            (BS.pack [0 .. 15])
            (hexBytes "f72d96f9a499d304b10411279e3c6c1b96c067e3")
            == Left BLEInternal.AuthenticationTagMismatch
    run "PXP §5.4.1: rejects an advertisement under another QR secret" $
        BLEInternal.decryptAdvertisementWithSecret (BS.pack [1 .. 16]) advertVector
            == Left BLEInternal.AuthenticationTagMismatch
    run "PXP §5.4.1: rejects nonzero reserved advertisement flags" $
        BLEInternal.decryptAdvertisementWithSecret
            (BS.pack [0 .. 15])
            (hexBytes "7d51e2d4a618398c9397587deaff53ec331d6fe7")
            == Left (BLEInternal.ReservedFlagsNonzero 1)
    run "PXP §5.4.1: rejects service data shorter than 20 bytes" $
        BLEInternal.decryptAdvertisementWithSecret (BS.pack [0 .. 15]) (BS.replicate 19 0)
            == Left (BLEInternal.AdvertisementTooShort 19)
    run "PXP §5.4.1: rejects QR secrets with a length other than 16 bytes" $
        BLEInternal.decryptAdvertisementWithSecret (BS.replicate 15 0) (BS.replicate 20 0)
            == Left (BLEInternal.QRSecretLengthInvalid 15)


tunnelTests :: IO ()
tunnelTests = do
    run "PXP §6.2: PSK = HKDF(QR secret, salt = advert plaintext, purpose 3) [Node vector]" $
        BLEInternal.derivePXPKey BLEInternal.PSKPurpose (BS.pack [0 .. 15]) advertPlaintext 32
            == pskVector
    run "PXP §6.1.1: tunnel ID = HKDF(QR secret, no salt, purpose 2) [Node vector]" $
        BLEInternal.derivePXPKey BLEInternal.TunnelIDPurpose (BS.pack [0 .. 15]) BS.empty 16
            == tunnelIdVector
    run "PXP §6.1.1: assigned tunnel domains 0 and 1" $
        map Tunnel.tunnelServerDomain [0, 1] == [Just "cable.ua5v.com", Just "cable.auth.com"]
    run "PXP §6.1.1: unassigned identifiers below 256 have no domain" $
        all ((== Nothing) . Tunnel.tunnelServerDomain) [2, 3, 255]
    run "PXP §6.1.1: hashed domains for identifiers from 256 [Node vector]" $
        map Tunnel.tunnelServerDomain [256, 260, 4660, 65535]
            == [ Just "cable.qz2ekwmnd332c.info"
               , Just "cable.ahbeeuk74xtkd.com"
               , Just "cable.x6dnkxkmx2odd.org"
               , Just "cable.lw6vahpb5pldb.net"
               ]
    run "PXP §6.1.1: connect path uses lower-case hex routing and tunnel IDs" $
        Tunnel.tunnelConnectPath (BS.pack [11, 12, 13]) tunnelIdVector
            == "/cable/connect/0b0c0d/de1d8150b45f03349b2b00a52e2e893e"
    run "PXP §6.1.1: connect path keeps leading zero nibbles" $
        Tunnel.tunnelConnectPath (BS.pack [0, 0xab, 1]) (BS.pack [0xf0])
            == "/cable/connect/00ab01/f0"


noiseTests :: IO ()
noiseTests =
    case (scalarOf 0x11, scalarOf 0x22) of
        (Just identity, Just ephemeral) -> do
            let
                initiated = Noise.initiateHandshake identity pskVector ephemeral
                completed = do
                    (_, initiator) <- initiated
                    Noise.completeHandshake initiator responseVector
                respondWith response = do
                    (_, initiator) <- initiated
                    Noise.completeHandshake initiator response
            run "PXP §6.2 KNpsk0: initial message matches the Node reference" $
                fmap fst initiated == Right msg1Vector
            run "PXP §6.2 KNpsk0: completes against the reference responder" $
                fmap (\(_, Noise.HandshakeHash hash) -> hash) completed == Right handshakeHashVector
            run "PXP §6.2: decrypts the phone's post-handshake message" $
                fmap fst (completed >>= \(crypter, _) -> Noise.decryptMessage crypter sealedPostVector)
                    == Right postHandshakeVector
            run "PXP §6.2: encrypts as the reference expects (first split key writes)" $
                fmap fst (completed >>= \(crypter, _) -> Noise.encryptMessage crypter (BS.pack [1, 4]))
                    == Right sealedDesktopVector
            run "PXP §6.2: does not accept its own direction's ciphertext" $
                fmap fst (completed >>= \(crypter, _) -> Noise.decryptMessage crypter sealedDesktopVector)
                    == Left Noise.MessageAuthenticationFailed
            run "PXP §6.2: rejects a replayed message (counter advances)" $
                fmap
                    fst
                    ( completed >>= \(crypter, _) -> do
                        (_, next) <- Noise.decryptMessage crypter sealedPostVector
                        Noise.decryptMessage next sealedPostVector
                    )
                    == Left Noise.MessageAuthenticationFailed
            run "PXP §6.2: rejects a tampered message" $
                fmap fst (completed >>= \(crypter, _) -> Noise.decryptMessage crypter (flipLast sealedPostVector))
                    == Left Noise.MessageAuthenticationFailed
            run "PXP §6.2: rejects a message shorter than its tag" $
                fmap fst (completed >>= \(crypter, _) -> Noise.decryptMessage crypter (BS.replicate 15 0))
                    == Left Noise.MessageAuthenticationFailed
            run "PXP §6.2: pads to 32 bytes including an aligned message" $
                map
                    ( \n ->
                        fmap
                            (BS.length . fst)
                            (completed >>= \(crypter, _) -> Noise.encryptMessage crypter (BS.replicate n 7))
                    )
                    [0, 31, 32, 33]
                    == map Right [48, 48, 80, 80]
            run "PXP §6.2 KNpsk0: rejects a tampered response" $
                failure (respondWith (flipLast responseVector)) == Just Noise.HandshakeAuthenticationFailed
            run "PXP §6.2 KNpsk0: rejects a response of the wrong length" $
                failure (respondWith (BS.init responseVector)) == Just (Noise.InvalidHandshakeResponseLength 80)
                    && failure (respondWith (responseVector <> BS.singleton 0))
                        == Just (Noise.InvalidHandshakeResponseLength 82)
            run "PXP §6.2 KNpsk0: rejects a point that is not on the curve" $
                failure (respondWith (BS.singleton 4 <> BS.replicate 64 0 <> BS.drop 65 responseVector))
                    == Just Noise.InvalidPeerPoint
            run "PXP §6.2 KNpsk0: rejects a compressed or malformed point prefix" $
                failure (respondWith (BS.cons 2 (BS.tail responseVector))) == Just Noise.InvalidPeerPoint
            run "PXP §6.2 KNpsk0: a different PSK fails at the responder's tag" $
                failure
                    ( do
                        (_, initiator) <- Noise.initiateHandshake identity (BS.replicate 32 0) ephemeral
                        Noise.completeHandshake initiator responseVector
                    )
                    == Just Noise.HandshakeAuthenticationFailed
            run "PXP §6.2 KNpsk0: rejects a PSK that is not 32 bytes" $
                fmap fst (Noise.initiateHandshake identity (BS.replicate 31 0) ephemeral)
                    == Left (Noise.InvalidPSKLength 31)
        _ -> run "test setup: fixed P-256 scalars" False


realmTests :: IO ()
realmTests = do
    let
        uuid = "0f8fad5b-d9cb-469f-a165-70867728950e"
        expected = "demo." <> uuid <> ".hasskey.invalid"
    run "RP ID: realm form <application>.<uuid>.hasskey.invalid" $
        fmap (Realm.rpIdText . Realm.realmRPId) (Realm.mkLocalRealm "demo" uuid) == Right expected
    run "RP ID: a realm RP ID parses back to the same realm" $
        isRight (Realm.parseRealmRPId expected)
            && Realm.parseRealmRPId expected == Realm.mkLocalRealm "demo" uuid
    run "RP ID: application names must be one lower-case DNS label" $
        all
            (\name -> Realm.mkLocalRealm name uuid == Left (Realm.InvalidApplicationName name))
            ["", "Demo", "-a", "a-", "a.b", "a_b", T.replicate 64 "a"]
    run "RP ID: a 63-character label is accepted" $
        isRight (Realm.mkLocalRealm (T.replicate 63 "a") uuid)
    run "RP ID: the UUID must be canonical lower-case" $
        all
            (\bad -> Realm.mkLocalRealm "demo" bad == Left (Realm.InvalidRealmUUID bad))
            [T.toUpper uuid, T.filter (/= '-') uuid, T.drop 1 uuid, T.replace "-" "_" uuid]
    run "RP ID: other suffixes and a missing application are not realms" $
        not
            ( any
                (isRight . Realm.parseRealmRPId)
                [ "demo." <> uuid <> ".hasskey.test"
                , uuid <> ".hasskey.invalid"
                , "hasskey.invalid"
                , "demo.hasskey.invalid"
                ]
            )
    run "RP ID: the test identifier is hasskey.test" $
        Realm.rpIdText Realm.hasskeyTestRPId == "hasskey.test"
    first <- Realm.newLocalRealm "demo"
    second <- Realm.newLocalRealm "demo"
    run "RP ID: new realms get distinct version-4 UUIDs" $
        case (first, second) of
            (Right a, Right b) ->
                Realm.realmUUID a /= Realm.realmUUID b
                    && T.index (Realm.realmUUID a) 14 == '4'
                    && T.index (Realm.realmUUID a) 19 `elem` ("89ab" :: String)
            _ -> False
    withTemporaryDirectory $ \directory -> do
        let
            path = directory </> "nested" </> "realm"
        created <- Realm.loadOrCreateRealm path "demo"
        loaded <- Realm.loadOrCreateRealm path "demo"
        stored <- BS.readFile path
        run "RP ID: the realm is created once and then reloaded, never regenerated" $
            isRight created && created == loaded
        run "RP ID: the realm file holds the RP ID" $
            either
                (const False)
                (\realm -> stored == TE.encodeUtf8 (Realm.rpIdText (Realm.realmRPId realm) <> "\n"))
                created
        mismatch <- Realm.loadOrCreateRealm path "other"
        run "RP ID: a stored realm for another application is refused" $
            mismatch == Left (Realm.RealmApplicationMismatch "other" "demo")
        let
            broken = directory </> "broken"
        BS.writeFile broken "not a realm"
        refused <- Realm.loadOrCreateRealm broken "demo"
        after <- BS.readFile broken
        run "RP ID: an unreadable realm file is reported and not replaced" $
            not (isRight refused) && after == "not a realm"
        rounds <-
            traverse
                ( \attempt -> do
                    let
                        racePath = directory </> ("race" <> show attempt) </> "realm"
                    gate <- newEmptyMVar
                    done <- traverse (const newEmptyMVar) [1 .. 16 :: Int]
                    traverse_
                        (\slot -> forkIO (readMVar gate >> Realm.loadOrCreateRealm racePath "demo" >>= putMVar slot))
                        done
                    putMVar gate ()
                    raced <- traverse takeMVar done
                    raceStored <- BS.readFile racePath
                    pure $ case raced of
                        Right realm : _ ->
                            all (== Right realm) raced
                                && raceStored == TE.encodeUtf8 (Realm.rpIdText (Realm.realmRPId realm) <> "\n")
                        _ -> False
                )
                [1 .. 50 :: Int]
        run "RP ID: concurrent initializations all get the same realm, the one stored" $ and rounds
        let
            existing = directory </> "existing"
            existingRPId = "demo.0f8fad5b-d9cb-469f-a165-70867728950e.hasskey.invalid"
        BS.writeFile existing (existingRPId <> "\n")
        kept <- Realm.loadOrCreateRealm existing "demo"
        keptBytes <- BS.readFile existing
        run "RP ID: an existing realm is loaded and its file left untouched" $
            fmap (Realm.rpIdText . Realm.realmRPId) kept == Right (TE.decodeUtf8 existingRPId)
                && keptBytes == existingRPId <> "\n"
        let
            crashed = directory </> "crashed" </> "realm"
        createDirectoryIfMissing True (takeDirectory crashed)
        -- What a process killed mid-write leaves: a partial temporary file only.
        BS.writeFile (crashed <> ".0123456789abcdef.tmp") "demo.0f8f"
        recovered <- Realm.loadOrCreateRealm crashed "demo"
        reloaded <- Realm.loadOrCreateRealm crashed "demo"
        run "RP ID: a partial temporary file from a crashed writer does not block or corrupt the realm" $
            isRight recovered && recovered == reloaded


ctapTests :: IO ()
ctapTests = do
    run "CTAP 2.x makeCredential: canonical CBOR matches the Node encoder" $
        CTAP.encodeMakeCredential vectorRPId "demo" (BS.replicate 16 0x55) "demo-user" "Demo User" cdhVector
            == hexBytes
                "01a5015820108a9107a11167c1d1090f07d6fd7dbf37f8cd8ad88a90fc1b3bc067c120fd2302a2626964783964656d6f2e30663866616435622d643963622d343639662d613136352d3730383637373238393530652e686173736b65792e696e76616c6964646e616d656464656d6f03a36269645055555555555555555555555555555555646e616d656964656d6f2d757365726b646973706c61794e616d656944656d6f20557365720481a263616c672664747970656a7075626c69632d6b657907a262726bf5627576f5"
    run "CTAP 2.x getAssertion: canonical CBOR matches the Node encoder" $
        CTAP.encodeGetAssertion vectorRPId cdhVector [credentialIdVector]
            == hexBytes
                "02a401783964656d6f2e30663866616435622d643963622d343639662d613136352d3730383637373238393530652e686173736b65792e696e76616c6964025820108a9107a11167c1d1090f07d6fd7dbf37f8cd8ad88a90fc1b3bc067c120fd230381a262696454c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c164747970656a7075626c69632d6b657905a2627570f5627576f5"
    run "CTAP 2.x getAssertion: an empty allow list omits key 3" $
        BS.take 2 (CTAP.encodeGetAssertion vectorRPId cdhVector []) == BS.pack [0x02, 0xa3]
    run "CTAP 2.x: a non-zero status is an error without a body" $
        failure (CTAP.decodeCTAPResponse (BS.pack [0x2e])) == Just (CTAP.CTAPStatus 0x2e)
    run "CTAP 2.x: an empty response is an error" $
        failure (CTAP.decodeCTAPResponse BS.empty) == Just CTAP.EmptyCTAPResponse
    run "CTAP 2.x: bytes after the CBOR body are rejected" $
        failure (CTAP.decodeCTAPResponse (makeCredentialResponseVector <> BS.singleton 0))
            == Just (CTAP.TrailingBytes 1)
    run "WebAuthn §6.1: parses attested credential data and the ES256 COSE key" $
        fmap
            ( fmap (\c -> (CTAP.attestedCredentialId c, CTAP.es256KeyBytes (CTAP.attestedKey c)))
                . CTAP.authAttested
                . CTAP.registrationAuthData
            )
            (CTAP.decodeCTAPResponse makeCredentialResponseVector >>= CTAP.decodeMakeCredentialResponse)
            == Right (Just (credentialIdVector, keyVector))
    run "WebAuthn §6.1: authenticator data with trailing bytes is rejected" $
        failure (CTAP.parseAuthenticatorData (assertionAuthBytes <> BS.singleton 0))
            == Just (CTAP.TrailingBytes 1)
    run "WebAuthn §6.1: authenticator data shorter than 37 bytes is rejected" $
        failure (CTAP.parseAuthenticatorData (BS.take 36 assertionAuthBytes))
            == Just (CTAP.InvalidField "authData")
    run "COSE: only ES256 keys are accepted (EdDSA -8 is refused)" $
        failure
            ( CTAP.decodeCTAPResponse (replaceHex "a5010203262001" "a5010203272001" makeCredentialResponseVector)
                >>= CTAP.decodeMakeCredentialResponse
            )
            == Just CTAP.UnsupportedCredentialKey
    run "COSE: a point that is not on P-256 is refused" $
        failure
            ( CTAP.decodeCTAPResponse (replaceHex "5b36890dacbd" "5b36890dacbe" makeCredentialResponseVector)
                >>= CTAP.decodeMakeCredentialResponse
            )
            == Just CTAP.UnsupportedCredentialKey


webAuthnTests :: IO ()
webAuthnTests = do
    let
        registration = CTAP.decodeCTAPResponse makeCredentialResponseVector >>= CTAP.decodeMakeCredentialResponse
        assertion = CTAP.decodeCTAPResponse getAssertionResponseVector >>= CTAP.decodeGetAssertionResponse
        noUv = CTAP.decodeCTAPResponse noUvResponseVector >>= CTAP.decodeGetAssertionResponse
        stored =
            either
                (const Nothing)
                (either (const Nothing) Just . WebAuthn.verifyRegistration vectorRPId userHandleVector)
                registration
    run "WebAuthn: a registration under the realm RP ID yields the ES256 credential" $
        fmap (CTAP.es256KeyBytes . WebAuthn.storedKey) stored == Just keyVector
    run "WebAuthn: a registration for another RP ID is refused" $
        fmap (WebAuthn.verifyRegistration Realm.hasskeyTestRPId userHandleVector) registration
            == Right (Left WebAuthn.RPIdHashMismatch)
    run "WebAuthn: a registration without attested credential data is refused" $
        fmap
            ( \a ->
                WebAuthn.verifyRegistration
                    vectorRPId
                    userHandleVector
                    (CTAP.Registration "none" (CTAP.assertionAuthData a))
            )
            assertion
            == Right (Left WebAuthn.MissingAttestedCredential)
    case (stored, assertion, noUv, CTAP.es256KeyFromBytes generatorKey) of
        (Just credential, Right signed, Right unverified, Just otherKey) -> do
            run "WebAuthn: verifies the ES256 signature over authData || clientDataHash" $
                fmap
                    (\verified -> (WebAuthn.verifiedSignCount verified, WebAuthn.unauthenticatedUserId verified))
                    (WebAuthn.verifyAssertion credential cdhVector signed)
                    == Right (0, Just (BS.replicate 16 0x55))
            run "WebAuthn: registration records the user handle in the stored credential" $
                WebAuthn.storedUserId credential == Just userHandleVector
            run "WebAuthn: a claimed user handle that differs from the stored one is refused" $
                failure
                    ( WebAuthn.verifyAssertion
                        credential {WebAuthn.storedUserId = Just (BS.replicate 16 0x56)}
                        cdhVector
                        signed
                    )
                    == Just WebAuthn.UnexpectedUserId
            run "WebAuthn: without a stored user handle the claimed one is reported unauthenticated" $
                fmap
                    WebAuthn.unauthenticatedUserId
                    (WebAuthn.verifyAssertion credential {WebAuthn.storedUserId = Nothing} cdhVector signed)
                    == Right (Just userHandleVector)
            run "WebAuthn: another challenge (client-data hash) fails the signature" $
                failure (WebAuthn.verifyAssertion credential (BS.replicate 32 0) signed)
                    == Just WebAuthn.SignatureInvalid
            run "WebAuthn: another public key fails the signature" $
                failure (WebAuthn.verifyAssertion credential {WebAuthn.storedKey = otherKey} cdhVector signed)
                    == Just WebAuthn.SignatureInvalid
            run "WebAuthn: a tampered signature is refused" $
                failure
                    ( WebAuthn.verifyAssertion
                        credential
                        cdhVector
                        signed {CTAP.assertionSignature = flipLast (CTAP.assertionSignature signed)}
                    )
                    `elem` [Just WebAuthn.SignatureInvalid, Just WebAuthn.MalformedSignature]
            run "WebAuthn: a signature that is not strict DER is refused" $
                failure
                    ( WebAuthn.verifyAssertion
                        credential
                        cdhVector
                        signed {CTAP.assertionSignature = CTAP.assertionSignature signed <> BS.singleton 0}
                    )
                    == Just WebAuthn.MalformedSignature
            run "WebAuthn: extra bytes inside the DER SEQUENCE are refused" $
                failure
                    ( WebAuthn.verifyAssertion
                        credential
                        cdhVector
                        signed {CTAP.assertionSignature = padSequence (CTAP.assertionSignature signed)}
                    )
                    == Just WebAuthn.MalformedSignature
            let
                withSignature der = WebAuthn.verifyAssertion credential cdhVector signed {CTAP.assertionSignature = der}
                lowR = BS.pack [0x7f] <> BS.drop 2 vectorR
            run "WebAuthn DER: the vector rebuilt from r and s keeps its sign-padding zeros and verifies" $
                derSignature vectorR vectorS == CTAP.assertionSignature signed
                    && isRight (withSignature (derSignature vectorR vectorS))
            run "WebAuthn DER: a minimal positive INTEGER below 0x80 is accepted as DER (wrong value)" $
                failure (withSignature (derSignature lowR vectorS)) == Just WebAuthn.SignatureInvalid
            traverse_
                ( \(label, der) ->
                    run ("WebAuthn DER: " <> label <> " is refused") $
                        failure (withSignature der) == Just WebAuthn.MalformedSignature
                )
                [ ("a negative r (high bit set, no sign-padding zero)", derSignature (BS.drop 1 vectorR) vectorS)
                , ("a negative s (high bit set, no sign-padding zero)", derSignature vectorR (BS.drop 1 vectorS))
                , ("a second leading zero before r", derSignature (BS.cons 0 vectorR) vectorS)
                , ("a second leading zero before s", derSignature vectorR (BS.cons 0 vectorS))
                , ("a leading zero before a byte below 0x80", derSignature (BS.cons 0 lowR) vectorS)
                , ("a zero INTEGER r", derSignature (BS.singleton 0) vectorS)
                , ("a zero-length INTEGER", derSignature BS.empty vectorS)
                ,
                    ( "a long-form INTEGER length"
                    , let
                        inner = BS.pack [0x02, 0x81, 0x21] <> vectorR <> derTLV 0x02 vectorS
                      in
                        derTLV 0x30 inner
                    )
                , ("a non-INTEGER tag for r", derTLV 0x30 (derTLV 0x03 vectorR <> derTLV 0x02 vectorS))
                , ("an INTEGER length running past the SEQUENCE", derTLV 0x30 (BS.pack [0x02, 0x40] <> vectorR))
                ]
            run "WebAuthn: the same assertion under another RP ID is refused" $
                failure
                    (WebAuthn.verifyAssertion credential {WebAuthn.storedRPId = Realm.hasskeyTestRPId} cdhVector signed)
                    == Just WebAuthn.RPIdHashMismatch
            run "WebAuthn: a response naming another credential is refused" $
                failure
                    ( WebAuthn.verifyAssertion
                        credential {WebAuthn.storedCredentialId = BS.replicate 20 0}
                        cdhVector
                        signed
                    )
                    == Just WebAuthn.UnexpectedCredential
            run "WebAuthn: user verification is required" $
                failure (WebAuthn.verifyAssertion credential cdhVector unverified) == Just WebAuthn.UserNotVerified
        _ -> run "test setup: decode the WebAuthn vectors" False
    let
        challenge = BS.pack [1, 2, 3]
    run "WebAuthn client data: the WebAuthn field order with a hasskey origin" $
        WebAuthn.clientDataJSON WebAuthn.Get vectorRPId challenge
            == "{\"type\":\"webauthn.get\",\"challenge\":\"AQID\",\"origin\":\"hasskey:"
                <> TE.encodeUtf8 (Realm.rpIdText vectorRPId)
                <> "\",\"crossOrigin\":false}"
    run "WebAuthn client data: ceremony, RP ID and challenge all change the hash" $
        let
            base = WebAuthn.clientDataHash WebAuthn.Get vectorRPId challenge
        in
            base /= WebAuthn.clientDataHash WebAuthn.Create vectorRPId challenge
                && base /= WebAuthn.clientDataHash WebAuthn.Get Realm.hasskeyTestRPId challenge
                && base /= WebAuthn.clientDataHash WebAuthn.Get vectorRPId (BS.pack [1, 2, 4])


evidenceTests :: IO ()
evidenceTests = do
    let
        challenge = BS.pack [0xa0 .. 0xbf]
        clientData = WebAuthn.clientDataJSON WebAuthn.Get vectorRPId challenge
        authenticatorKey =
            ECDSA.PrivateKey
                p256Curve
                (BS.foldl' (\acc b -> acc * 256 + fromIntegral b) 0 (BS.replicate 32 0x44))
    ECDSA.Signature r s <-
        ECDSA.sign authenticatorKey SHA256 (assertionAuthBytes <> sha256Bytes clientData)
    let
        evidence =
            WebAuthn.AssertionEvidence {
                WebAuthn.evidenceCredentialId = credentialIdVector
                , WebAuthn.evidenceAuthenticatorData = assertionAuthBytes
                , WebAuthn.evidenceClientDataJSON = clientData
                , WebAuthn.evidenceSignature = derSignature (derIntegerContent r) (derIntegerContent s)
                }
        credential =
            either
                (const Nothing)
                (either (const Nothing) Just . WebAuthn.verifyRegistration vectorRPId userHandleVector)
                (CTAP.decodeCTAPResponse makeCredentialResponseVector >>= CTAP.decodeMakeCredentialResponse)
    case credential of
        Nothing -> run "test setup: decode the registration vector" False
        Just stored -> do
            let
                check = WebAuthn.verifyEvidence stored challenge
            run "Evidence: a stored assertion verifies again from its bytes and the challenge" $
                fmap WebAuthn.verifiedSignCount (check evidence) == Right 0
            run "Evidence: another challenge is refused" $
                failure (WebAuthn.verifyEvidence stored (BS.replicate 32 0) evidence)
                    == Just WebAuthn.ClientDataMismatch
            run "Evidence: edited client data is refused even if re-signed bytes were swapped in" $
                failure
                    ( check
                        evidence {
                            WebAuthn.evidenceClientDataJSON =
                                WebAuthn.clientDataJSON WebAuthn.Create vectorRPId challenge
                            }
                    )
                    == Just WebAuthn.ClientDataMismatch
            run "Evidence: the same evidence under another RP ID is refused" $
                failure
                    (WebAuthn.verifyEvidence stored {WebAuthn.storedRPId = Realm.hasskeyTestRPId} challenge evidence)
                    == Just WebAuthn.ClientDataMismatch
            run "Evidence: another credential ID is refused" $
                failure (check evidence {WebAuthn.evidenceCredentialId = BS.replicate 20 0})
                    == Just WebAuthn.UnexpectedCredential
            run "Evidence: tampered authenticator data fails the signature" $
                failure (check evidence {WebAuthn.evidenceAuthenticatorData = flipLast assertionAuthBytes})
                    == Just WebAuthn.SignatureInvalid
            run "Evidence: truncated authenticator data is refused as malformed" $
                failure (check evidence {WebAuthn.evidenceAuthenticatorData = BS.take 36 assertionAuthBytes})
                    == Just WebAuthn.MalformedAuthenticatorData
            run "Evidence: a tampered signature is refused" $
                failure
                    (check evidence {WebAuthn.evidenceSignature = flipLast (WebAuthn.evidenceSignature evidence)})
                    `elem` [Just WebAuthn.SignatureInvalid, Just WebAuthn.MalformedSignature]


{- | Regression tests for the security review fixes: bounded and strict
parsing, validation before the QR code is shown, and fail-closed limits.
-}
securityTests :: IO ()
securityTests = do
    let
        registration =
            CTAP.decodeCTAPResponse makeCredentialResponseVector
                >>= CTAP.decodeMakeCredentialResponse
        stored =
            either
                (const Nothing)
                (either (const Nothing) Just . WebAuthn.verifyRegistration vectorRPId userHandleVector)
                registration
    -- CBOR strictness (decodeCTAPResponse)
    run "Security CBOR: a response over the size cap is refused before parsing" $
        failure (CTAP.decodeCTAPResponse (BS.cons 0 (BS.replicate 65_536 0)))
            == Just (CTAP.ResponseTooLarge 65_537)
    run "Security CBOR: a response exactly at the size cap still decodes" $
        isRight
            ( CTAP.decodeCTAPResponse
                (BS.pack [0, 0x5a, 0, 0, 0xff, 0xfa] <> BS.replicate 65_530 0)
            )
    run "Security CBOR: duplicate top-level map keys are refused" $
        failure (CTAP.decodeCTAPResponse (BS.pack [0, 0xa2, 1, 1, 1, 2]))
            == Just CTAP.DuplicateMapKey
    run "Security CBOR: duplicate nested map keys are refused" $
        failure
            (CTAP.decodeCTAPResponse (BS.pack [0, 0xa1, 1, 0xa2, 0x61, 0x61, 1, 0x61, 0x61, 2]))
            == Just CTAP.DuplicateMapKey
    run "Security CBOR: a duplicate key in non-shortest form is still a duplicate" $
        failure (CTAP.decodeCTAPResponse (BS.pack [0, 0xa2, 1, 1, 0x18, 1, 2]))
            == Just CTAP.DuplicateMapKey
    run "Security CBOR: indefinite-length maps, arrays, bytes and text are refused" $
        all
            ( (== Just CTAP.IndefiniteLengthCBOR)
                . failure
                . CTAP.decodeCTAPResponse
                . BS.pack
            )
            [ [0, 0xbf, 1, 2, 0xff]
            , [0, 0xa1, 1, 0x9f, 1, 0xff]
            , [0, 0x5f, 0x41, 0, 0xff]
            , [0, 0x7f, 0x61, 0x61, 0xff]
            ]
    run "Security CBOR: nesting at the depth limit decodes, one more level is refused" $
        let
            nested levels = BS.cons 0 (BS.replicate levels 0x81 <> BS.singleton 0)
        in
            isRight (CTAP.decodeCTAPResponse (nested 31))
                && failure (CTAP.decodeCTAPResponse (nested 32))
                    == Just CTAP.CBORNestingTooDeep
                && failure (CTAP.decodeCTAPResponse (nested 10_000))
                    == Just CTAP.CBORNestingTooDeep
    run "Security CBOR: reserved additional information and a lone break are refused" $
        all
            (not . isRight . CTAP.decodeCTAPResponse . BS.pack)
            [[0, 0x1c], [0, 0xff], [0, 0xa1, 1], [0, 0x42, 1]]
    run "Security CBOR: a legitimately nested duplicate-free response still decodes" $
        isRight
            ( CTAP.decodeCTAPResponse
                ( BS.cons
                    0
                    ( toStrictByteString
                        ( encodeTerm
                            ( TMap
                                [ (TInt 1, TMap [(TString "id", TBytes credentialIdVector)])
                                , (TInt 2, TList [TMap [(TInt 1, TBool True)], TString "x"])
                                ]
                            )
                        )
                    )
                )
            )
    run "Security CBOR: duplicate keys in authenticator-data extensions are refused" $
        let
            withExtensions extension =
                BS.take 32 assertionAuthBytes
                    <> BS.singleton 0x85
                    <> BS.drop 33 assertionAuthBytes
                    <> extension
        in
            failure (CTAP.parseAuthenticatorData (withExtensions (BS.pack [0xa2, 1, 1, 1, 2])))
                == Just CTAP.DuplicateMapKey
                && failure
                    (CTAP.parseAuthenticatorData (withExtensions (BS.pack [0xbf, 1, 2, 0xff])))
                    == Just CTAP.IndefiniteLengthCBOR
    run "Security: oversized authenticator data is refused" $
        failure (CTAP.parseAuthenticatorData (BS.replicate 65_537 0))
            == Just (CTAP.InvalidField "authData")
    -- Registration validation
    run "Security registration: an attestation format other than none is refused" $
        case registration of
            Right reg ->
                all
                    ( \fmt ->
                        WebAuthn.verifyRegistration
                            vectorRPId
                            userHandleVector
                            reg {CTAP.registrationFormat = fmt}
                            == Left (WebAuthn.UnsupportedAttestationFormat fmt)
                    )
                    ["packed", "", "none ", "NONE"]
            Left _ -> False
    run "Security registration: credential ID length must be 1..1023 bytes" $
        case registration of
            Right reg ->
                all
                    ( \size ->
                        WebAuthn.verifyRegistration
                            vectorRPId
                            userHandleVector
                            (withAttestedId (BS.replicate size 0x61) reg)
                            == Left (WebAuthn.InvalidCredentialIdLength size)
                    )
                    [0, 1024, 2048]
                    && all
                        ( \size ->
                            fmap
                                (BS.length . WebAuthn.storedCredentialId)
                                ( WebAuthn.verifyRegistration
                                    vectorRPId
                                    userHandleVector
                                    (withAttestedId (BS.replicate size 0x61) reg)
                                )
                                == Right size
                        )
                        [1, 20, 1023]
            Left _ -> False
    run "Security registration: user handle length must be 1..64 bytes" $
        case registration of
            Right reg ->
                all
                    ( \size ->
                        WebAuthn.verifyRegistration vectorRPId (BS.replicate size 0x55) reg
                            == Left (WebAuthn.InvalidUserHandleLength size)
                    )
                    [0, 65, 256]
                    && all
                        ( \size ->
                            fmap
                                WebAuthn.storedUserId
                                (WebAuthn.verifyRegistration vectorRPId (BS.replicate size 0x55) reg)
                                == Right (Just (BS.replicate size 0x55))
                        )
                        [1, 16, 64]
            Left _ -> False
    run "Security assertion: a credential descriptor type other than public-key is refused" $
        failure
            ( CTAP.decodeCTAPResponse
                (replaceHex "7075626c69632d6b6579" "7075626c69632d6b657a" getAssertionResponseVector)
                >>= CTAP.decodeGetAssertionResponse
            )
            == Just (CTAP.InvalidField "credential.type")
    run "Security assertion: a non-text credential descriptor type is refused" $
        failure
            ( CTAP.decodeCTAPResponse (descriptorResponse (Just (TInt 3)))
                >>= CTAP.decodeGetAssertionResponse
            )
            == Just (CTAP.InvalidField "credential.type")
    run "Security assertion: a descriptor without a type is accepted (CTAP may omit it)" $
        fmap
            CTAP.assertionCredentialId
            ( CTAP.decodeCTAPResponse (descriptorResponse Nothing)
                >>= CTAP.decodeGetAssertionResponse
            )
            == Right (Just credentialIdVector)
    -- Challenge minimum length
    case stored of
        Nothing -> run "test setup: stored credential for security tests" False
        Just credential -> do
            let
                evidenceFor challenge =
                    WebAuthn.AssertionEvidence {
                        WebAuthn.evidenceCredentialId = credentialIdVector
                        , WebAuthn.evidenceAuthenticatorData = assertionAuthBytes
                        , WebAuthn.evidenceClientDataJSON =
                            WebAuthn.clientDataJSON WebAuthn.Get vectorRPId challenge
                        , WebAuthn.evidenceSignature = BS.replicate 8 0
                        }
            run "Security evidence: a challenge under 16 bytes is refused" $
                failure (WebAuthn.verifyEvidence credential BS.empty (evidenceFor BS.empty))
                    == Just (WebAuthn.ChallengeTooShort 0)
                    && failure
                        ( WebAuthn.verifyEvidence
                            credential
                            (BS.replicate 15 1)
                            (evidenceFor (BS.replicate 15 1))
                        )
                        == Just (WebAuthn.ChallengeTooShort 15)
            run "Security evidence: a 16-byte challenge is not refused for its length" $
                failure
                    ( WebAuthn.verifyEvidence
                        credential
                        (BS.replicate 16 1)
                        (evidenceFor (BS.replicate 16 1))
                    )
                    == Just WebAuthn.MalformedSignature
            ceremonyValidationTests credential
    -- thirdPartyRPId validation and client-data escaping
    run "Security RP ID: ordinary third-party RP IDs are accepted unchanged" $
        all
            ( \rpId ->
                fmap Realm.rpIdText (Realm.thirdPartyRPId rpId) == Right rpId
            )
            [ "example.com"
            , "sub.example.co.uk"
            , "localhost"
            , "xn--nxasmq6b.example"
            , "a-b.example.com"
            , "Example.COM"
            , T.replicate 63 "a"
                <> "."
                <> T.replicate 63 "b"
                <> "."
                <> T.replicate 63 "c"
                <> "."
                <> T.replicate 61 "d"
            ]
    run "Security RP ID: malformed or impersonating third-party RP IDs are refused" $
        all
            ( \rpId ->
                Realm.thirdPartyRPId rpId == Left (Realm.InvalidThirdPartyRPId rpId)
            )
            [ ""
            , " "
            , " example.com"
            , "example.com "
            , "exa mple.com"
            , "\"example.com\""
            , "example\\.com"
            , "example.com\n"
            , "example.com\1"
            , "-example.com"
            , "example-.com"
            , "example..com"
            , ".example.com"
            , "example.com."
            , "exam_ple.com"
            , "example.com:443"
            , "example.com/path"
            , "192.168.0.1"
            , "foo.hasskey.invalid"
            , "hasskey.invalid"
            , "hasskey.test"
            , "FOO.HASSKEY.INVALID"
            , T.replicate 64 "a" <> ".example.com"
            , T.replicate 63 "a"
                <> "."
                <> T.replicate 63 "b"
                <> "."
                <> T.replicate 63 "c"
                <> "."
                <> T.replicate 62 "d"
            , "ex\228mple.com"
            ]
    run "Security client data: JSON string escaping covers quotes, backslash and controls" $
        WebAuthn.escapeJSONString "a\"b\\c\nd\1e"
            == "a\\\"b\\\\c\\nd\\u0001e"
            && WebAuthn.escapeJSONString "plain.example.com" == "plain.example.com"
    -- Noise padding strictness
    run "Security Noise: well-formed padding is stripped" $
        Noise.stripPadding (BS.pack [97, 98, 99] <> BS.replicate 28 0 <> BS.singleton 28)
            == Right (BS.pack [97, 98, 99])
            && Noise.stripPadding (BS.replicate 31 0 <> BS.singleton 31) == Right BS.empty
            && Noise.stripPadding
                (BS.replicate 32 7 <> BS.replicate 31 0 <> BS.singleton 31)
                == Right (BS.replicate 32 7)
    run "Security Noise: nonzero padding bytes are refused" $
        Noise.stripPadding (BS.pack [97] <> BS.replicate 29 0 <> BS.pack [1, 30])
            == Left Noise.InvalidMessagePadding
    run "Security Noise: a padded length that is not a multiple of 32 is refused" $
        all
            ((== Left Noise.InvalidMessagePadding) . Noise.stripPadding)
            [BS.empty, BS.replicate 31 0, BS.replicate 33 0, BS.singleton 0]
    run "Security Noise: a padding length of 32 or more is refused" $
        all
            ( (== Left Noise.InvalidMessagePadding)
                . Noise.stripPadding
                . (\n -> BS.replicate 31 0 <> BS.singleton n)
            )
            [32, 100, 255]
    -- Tunnel limits and helpers
    run "Security tunnel: WebSocket frame and message limits are both 256 KiB" $
        WS.connectionFramePayloadSizeLimit Tunnel.tunnelConnectionOptions
            == WS.SizeLimit 262_144
            && WS.connectionMessageDataSizeLimit Tunnel.tunnelConnectionOptions
                == WS.SizeLimit 262_144
    run "Security tunnel: the upgrade capture keeps chunks in order up to its cap" $
        let
            capture =
                foldl
                    Tunnel.addUpgradeChunk
                    Tunnel.emptyUpgradeCapture
                    [BS.replicate 8_000 97, BS.replicate 8_000 98, BS.replicate 384 99]
        in
            Tunnel.upgradeCaptureBytes capture
                == Just
                    ( BS.replicate 8_000 97
                        <> BS.replicate 8_000 98
                        <> BS.replicate 384 99
                    )
    run "Security tunnel: an upgrade capture over 16 KiB is discarded, not truncated" $
        let
            capture =
                foldl
                    Tunnel.addUpgradeChunk
                    Tunnel.emptyUpgradeCapture
                    [BS.replicate 16_384 97, BS.singleton 98]
            manySmall =
                foldl
                    Tunnel.addUpgradeChunk
                    Tunnel.emptyUpgradeCapture
                    (replicate 200 (BS.replicate 100 97))
        in
            Tunnel.upgradeCaptureBytes capture == Nothing
                && Tunnel.upgradeCaptureBytes manySmall == Nothing
    run "Security tunnel: error text has control characters removed and a length cap" $
        Tunnel.sanitizeTunnelErrorText "a\0b\nc\DELd\te"
            == "a b c d e"
            && length (Tunnel.sanitizeTunnelErrorText (replicate 500 'x')) == 200
            && Tunnel.sanitizeTunnelErrorText "plain error" == "plain error"
    tunnelExchangeTests
    -- Realm file size cap
    withTemporaryDirectory $ \directory -> do
        let
            rpIdText = "demo.0f8fad5b-d9cb-469f-a165-70867728950e.hasskey.invalid"
            padded total =
                TE.encodeUtf8 rpIdText
                    <> BS.replicate (total - BS.length (TE.encodeUtf8 rpIdText)) 32
            atCap = directory </> "at-cap"
            overCap = directory </> "over-cap"
        BS.writeFile atCap (padded 4096)
        BS.writeFile overCap (padded 4097)
        loaded <- Realm.loadOrCreateRealm atCap "demo"
        refused <- Realm.loadOrCreateRealm overCap "demo"
        after <- BS.readFile overCap
        run "Security realm: a realm file at the 4 KiB cap loads, one byte over is refused" $
            isRight loaded
                && refused == Left (Realm.RealmFileTooLarge overCap 4097)
                && after == padded 4097


-- | Ceremony inputs are validated before the QR renderer is ever called.
ceremonyValidationTests :: WebAuthn.StoredCredential -> IO ()
ceremonyValidationTests credential = do
    let
        counting ref =
            Hasskey.defaultOptions {
                Hasskey.optionShowQR = \_ -> do
                    modifyIORef' ref (+ 1)
                    pure (Left QRDataTooLong)
                }
        user size = Hasskey.User (BS.replicate size 7) "alice" "Alice"
    traverse_
        ( \timeout -> do
            shown <- newIORef (0 :: Int)
            result <-
                Hasskey.register
                    (counting shown) {Hasskey.optionProximityTimeout = timeout}
                    vectorRPId
                    "demo"
                    (user 16)
            count <- readIORef shown
            run
                ("Security ceremony: proximity timeout " <> show timeout <> " is refused before the QR")
                (result == Left (Hasskey.InvalidProximityTimeout timeout) && count == 0)
        )
        [0, -5, 600_001]
    traverse_
        ( \size -> do
            shown <- newIORef (0 :: Int)
            result <- Hasskey.register (counting shown) vectorRPId "demo" (user size)
            count <- readIORef shown
            run
                ("Security ceremony: user ID of " <> show size <> " bytes is refused before the QR")
                (result == Left (Hasskey.InvalidUserIdLength size) && count == 0)
        )
        [0, 65]
    traverse_
        ( \(label, options, size) -> do
            shown <- newIORef (0 :: Int)
            result <-
                Hasskey.register
                    (counting shown) {Hasskey.optionProximityTimeout = options}
                    vectorRPId
                    "demo"
                    (user size)
            count <- readIORef shown
            run
                ("Security ceremony: " <> label <> " reaches the QR renderer")
                (result == Left (Hasskey.QRDisplayFailed QRDataTooLong) && count == 1)
        )
        [ ("a 1-byte user ID", 120_000, 1)
        , ("a 64-byte user ID", 120_000, 64)
        , ("a 10-minute proximity timeout", 600_000, 16)
        ]
    shownEmpty <- newIORef (0 :: Int)
    emptyResult <- Hasskey.authenticate (counting shownEmpty) vectorRPId []
    emptyCount <- readIORef shownEmpty
    run "Security ceremony: no candidate credentials is refused before the QR" $
        emptyResult == Left Hasskey.NoMatchingCredentials && emptyCount == 0
    shownOther <- newIORef (0 :: Int)
    otherResult <-
        Hasskey.authenticate
            (counting shownOther)
            vectorRPId
            [credential {WebAuthn.storedRPId = Realm.hasskeyTestRPId}]
    otherCount <- readIORef shownOther
    run "Security ceremony: credentials only for another RP ID are refused before the QR" $
        otherResult == Left Hasskey.NoMatchingCredentials && otherCount == 0
    shownShort <- newIORef (0 :: Int)
    shortResult <-
        Hasskey.authenticateChallenge
            (counting shownShort)
            vectorRPId
            (BS.replicate 15 1)
            [credential]
    shortCount <- readIORef shownShort
    run "Security ceremony: a challenge under 16 bytes is refused before the QR" $
        shortResult == Left (Hasskey.InvalidChallengeLength 15) && shortCount == 0
    shownLong <- newIORef (0 :: Int)
    longResult <-
        Hasskey.authenticateChallenge
            (counting shownLong)
            vectorRPId
            (BS.replicate 16 1)
            [credential]
    longCount <- readIORef shownLong
    run "Security ceremony: a 16-byte challenge reaches the QR renderer" $
        longResult == Left (Hasskey.QRDisplayFailed QRDataTooLong) && longCount == 1
    shownTimeout <- newIORef (0 :: Int)
    timeoutResult <-
        Hasskey.authenticate
            (counting shownTimeout) {Hasskey.optionProximityTimeout = 0}
            vectorRPId
            [credential]
    timeoutCount <- readIORef shownTimeout
    run "Security ceremony: an invalid timeout is refused before the QR (authenticate)" $
        timeoutResult == Left (Hasskey.InvalidProximityTimeout 0) && timeoutCount == 0


{- | The CTAP exchange over fake send/receive actions: update cap, deadline,
and serialization under the tunnel lock.
-}
tunnelExchangeTests :: IO ()
tunnelExchangeTests = do
    let
        fakeExchange queued = do
            queue <- newIORef queued
            sent <- newIORef []
            lock <- newMVar ()
            let
                send message = do
                    modifyIORef' sent (<> [message])
                    pure (Right ())
                receive = do
                    messages <- readIORef queue
                    case messages of
                        [] -> threadDelay 5_000_000 >> pure (Left Tunnel.TunnelTimedOut)
                        message : rest -> do
                            writeIORef queue rest
                            pure (Right message)
            pure (lock, sent, send, receive)
        update = BS.pack [2, 9]
        response = BS.pack [1, 0, 0xa0]
    (lock1, sent1, send1, receive1) <- fakeExchange [update, update, response]
    result1 <- Tunnel.transactCTAPWith lock1 5_000_000 send1 receive1 (BS.pack [2, 0xa0])
    sentMessages1 <- readIORef sent1
    run "Security tunnel: update messages are skipped until the CTAP response" $
        result1 == Right (BS.pack [0, 0xa0])
            && sentMessages1 == [BS.pack [1, 2, 0xa0]]
    (lock2, _, send2, receive2) <- fakeExchange (replicate 100 update <> [response])
    result2 <- Tunnel.transactCTAPWith lock2 5_000_000 send2 receive2 (BS.singleton 2)
    run "Security tunnel: 100 update messages are still accepted" $
        result2 == Right (BS.pack [0, 0xa0])
    (lock3, _, send3, receive3) <- fakeExchange (replicate 101 update <> [response])
    result3 <- Tunnel.transactCTAPWith lock3 5_000_000 send3 receive3 (BS.singleton 2)
    run "Security tunnel: the 101st update message ends the exchange" $
        result3 == Left Tunnel.TunnelTooManyUpdates
    (lock4, _, send4, receive4) <- fakeExchange [BS.pack [3, 0]]
    result4 <- Tunnel.transactCTAPWith lock4 5_000_000 send4 receive4 (BS.singleton 2)
    run "Security tunnel: an unexpected message type ends the exchange" $
        result4 == Left (Tunnel.TunnelUnexpectedMessage (Just 3))
    (lock5, _, send5, receive5) <- fakeExchange []
    result5 <- Tunnel.transactCTAPWith lock5 50_000 send5 receive5 (BS.singleton 2)
    run "Security tunnel: the whole CTAP exchange has a deadline" $
        result5 == Left Tunnel.TunnelTimedOut
    lock6 <- newMVar ()
    result6 <-
        Tunnel.transactCTAPWith
            lock6
            5_000_000
            (\_ -> pure (Left (Tunnel.TunnelIOFailed "boom")))
            (pure (Right response))
            (BS.singleton 2)
    run "Security tunnel: a send failure ends the exchange" $
        result6 == Left (Tunnel.TunnelIOFailed "boom")
    lock7 <- newMVar ()
    result7 <-
        Tunnel.shutdownTunnelWith
            lock7
            50_000
            (\_ -> threadDelay 5_000_000 >> pure (Right ()))
    run "Security tunnel: shutdown has a deadline" $
        result7 == Left Tunnel.TunnelTimedOut
    -- Two concurrent exchanges on one lock must not interleave: the second
    -- send happens only after the first exchange finished.
    events <- newIORef ([] :: [String])
    lock8 <- newMVar ()
    let
        exchange label =
            Tunnel.transactCTAPWith
                lock8
                5_000_000
                ( \_ -> do
                    modifyIORef' events (<> ["send" <> label])
                    pure (Right ())
                )
                ( do
                    threadDelay 50_000
                    modifyIORef' events (<> ["receive" <> label])
                    pure (Right response)
                )
                (BS.singleton 2)
    doneA <- newEmptyMVar
    doneB <- newEmptyMVar
    _ <- forkIO (exchange "A" >>= putMVar doneA)
    _ <- forkIO (exchange "B" >>= putMVar doneB)
    resultA <- takeMVar doneA
    resultB <- takeMVar doneB
    order <- readIORef events
    run "Security tunnel: concurrent exchanges are serialized by the tunnel lock" $
        isRight resultA
            && isRight resultB
            && order
                `elem` [ ["sendA", "receiveA", "sendB", "receiveB"]
                       , ["sendB", "receiveB", "sendA", "receiveA"]
                       ]


withAttestedId :: BS.ByteString -> CTAP.Registration -> CTAP.Registration
withAttestedId credentialId registration =
    registration {
        CTAP.registrationAuthData =
            (CTAP.registrationAuthData registration) {
                CTAP.authAttested =
                    fmap
                        (\attested -> attested {CTAP.attestedCredentialId = credentialId})
                        (CTAP.authAttested (CTAP.registrationAuthData registration))
                }
        }


{- | A getAssertion response whose credential descriptor carries the given
@type@ value, or none.
-}
descriptorResponse :: Maybe Term -> BS.ByteString
descriptorResponse descriptorType =
    BS.cons 0 . toStrictByteString . encodeTerm $
        TMap
            [
                ( TInt 1
                , TMap
                    ( (TString "id", TBytes credentialIdVector)
                        : maybe [] (\value -> [(TString "type", value)]) descriptorType
                    )
                )
            , (TInt 2, TBytes assertionAuthBytes)
            , (TInt 3, TBytes (BS.replicate 8 1))
            ]


-- | Minimal non-negative DER INTEGER contents.
derIntegerContent :: Integer -> BS.ByteString
derIntegerContent n =
    let
        magnitude =
            BS.reverse
                (BS.unfoldr (\v -> if v == 0 then Nothing else Just (fromIntegral (v `mod` 256), v `div` 256)) n)
    in
        case BS.uncons magnitude of
            Just (first, _) | first >= 0x80 -> BS.cons 0 magnitude
            Nothing -> BS.singleton 0
            _ -> magnitude


sha256Bytes :: BS.ByteString -> BS.ByteString
sha256Bytes = convert . hashWith SHA256


-- * Fixtures


vectorRPId :: Realm.RPId
vectorRPId =
    either
        (const Realm.hasskeyTestRPId)
        Realm.realmRPId
        (Realm.parseRealmRPId "demo.0f8fad5b-d9cb-469f-a165-70867728950e.hasskey.invalid")


-- CTAP vectors from an independent Node CBOR encoder and OpenSSL ECDSA
-- (authenticator key 0x44 repeated).

cdhVector :: BS.ByteString
cdhVector = hexBytes "108a9107a11167c1d1090f07d6fd7dbf37f8cd8ad88a90fc1b3bc067c120fd23"


-- The user handle in the getAssertion vector (16 bytes of 0x55).
userHandleVector :: BS.ByteString
userHandleVector = BS.replicate 16 0x55


credentialIdVector :: BS.ByteString
credentialIdVector = BS.replicate 20 0xc1


keyVector :: BS.ByteString
keyVector =
    hexBytes "5b36890dacbd7c9a96bb74a1ee28b3d2d75b72e09a20ef25cf8e6fd8a9f0350d"
        <> hexBytes "0e14bed8d4682a34d83538bdff5b96e89a6666ec0db5745d02fa1210072df75a"


-- | The P-256 generator, a valid key that did not sign anything here.
generatorKey :: BS.ByteString
generatorKey =
    hexBytes "6b17d1f2e12c4247f8bce6e563a440f277037d812deb33a0f4a13945d898c296"
        <> hexBytes "4fe342e2fe1a7f9b8ee7eb4a7c0f9e162bce33576b315ececbb6406837bf51f5"


makeCredentialResponseVector :: BS.ByteString
makeCredentialResponseVector =
    hexBytes
        "00a301646e6f6e650258989026e2737d8545671e0001dab9a6a817afde3eeb73f6bb05d931575f1f0f8a854500000000aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa0014c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1a50102032620012158205b36890dacbd7c9a96bb74a1ee28b3d2d75b72e09a20ef25cf8e6fd8a9f0350d2258200e14bed8d4682a34d83538bdff5b96e89a6666ec0db5745d02fa1210072df75a03a0"


getAssertionResponseVector :: BS.ByteString
getAssertionResponseVector =
    hexBytes
        "00a401a262696454c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c164747970656a7075626c69632d6b65790258259026e2737d8545671e0001dab9a6a817afde3eeb73f6bb05d931575f1f0f8a8505000000000358483046022100cd02f2887fa09b552910563f57b3f7150b2f4c4357c9721956c615e8a56a6b44022100b08984878e81c2daa70dbbb794e899249ddada83df004f79c6d50fc7fa3b269c04a16269645055555555555555555555555555555555"


noUvResponseVector :: BS.ByteString
noUvResponseVector =
    hexBytes
        "00a20258259026e2737d8545671e0001dab9a6a817afde3eeb73f6bb05d931575f1f0f8a850100000000035846304402203f00a547b3c2ae5c5f47d72f4762d64aa6f9abe63a2b3390f8f2c30ed7cc8ca402200c47ccb715729ab366a7e7c964fc0bd78b524bcce390bb51277fb0df2b3560b9"


assertionAuthBytes :: BS.ByteString
assertionAuthBytes =
    either
        (const BS.empty)
        (CTAP.authDataBytes . CTAP.assertionAuthData)
        (CTAP.decodeCTAPResponse getAssertionResponseVector >>= CTAP.decodeGetAssertionResponse)


replaceHex :: String -> String -> BS.ByteString -> BS.ByteString
replaceHex from to bytes =
    let
        (before, after) = BS.breakSubstring (hexBytes from) bytes
    in
        if BS.null after then bytes else before <> hexBytes to <> BS.drop (BS.length (hexBytes from)) after


-- | Grow a DER SEQUENCE by one zero byte inside it (short-form length).
padSequence :: BS.ByteString -> BS.ByteString
padSequence der = case BS.unpack (BS.take 2 der) of
    [0x30, len] -> BS.pack [0x30, len + 1] <> BS.drop 2 der <> BS.singleton 0
    _ -> der


-- | Contents of r and s in the assertion vector: both carry a sign-padding zero.
vectorR, vectorS :: BS.ByteString
vectorR = hexBytes "00cd02f2887fa09b552910563f57b3f7150b2f4c4357c9721956c615e8a56a6b44"
vectorS = hexBytes "00b08984878e81c2daa70dbbb794e899249ddada83df004f79c6d50fc7fa3b269c"


-- | ECDSA-Sig-Value from INTEGER contents, taken as given (short-form lengths).
derSignature :: BS.ByteString -> BS.ByteString -> BS.ByteString
derSignature r s = derTLV 0x30 (derTLV 0x02 r <> derTLV 0x02 s)


derTLV :: Word8 -> BS.ByteString -> BS.ByteString
derTLV tag content = BS.pack [tag, fromIntegral (BS.length content)] <> content


isRight :: Either e a -> Bool
isRight = either (const False) (const True)


-- | A fresh directory under the OS temporary directory, removed afterwards.
withTemporaryDirectory :: (FilePath -> IO ()) -> IO ()
withTemporaryDirectory action = do
    base <- getTemporaryDirectory
    suffix <- getRandomBytes 8 :: IO BS.ByteString
    let
        directory = base </> ("hasskey-test-" <> concatMap show (BS.unpack suffix))
    createDirectory directory
    action directory `finally` removeDirectoryRecursive directory


basePoint :: Point
basePoint = ECC.pointBaseMul p256Curve 1


webSocketOnly :: NonEmpty QRChannel
webSocketOnly = WebSocketChannel :| []


-- | A QR session whose secret matches the advertisement vector.
vectorSession :: QRSession
vectorSession =
    QRSession {
        qrSessionUri = ""
        , qrSessionSecret = BS.pack [0 .. 15]
        , qrSessionPrivateKey = ECDSA.PrivateKey p256Curve 1
        , qrSessionFlow = GetAssertion
        , qrSessionChannels = webSocketOnly
        , qrSessionTransportPolicy = NetworkAllowed
        }


advertVector :: BS.ByteString
advertVector = hexBytes "f72d96f9a499d304b10411279e3c6c1b96c067e2"


advertPlaintext :: BS.ByteString
advertPlaintext = BS.pack ([0] <> [1 .. 10] <> [11, 12, 13] <> [2, 0])


expectedAdvertisement :: BS.ByteString -> BLEInternal.BLEAdvertisement
expectedAdvertisement suffix =
    BLEInternal.BLEAdvertisement {
        BLEInternal.advertisementPlaintext = advertPlaintext
        , BLEInternal.connectionNonce = BS.pack [1 .. 10]
        , BLEInternal.routingId = BS.pack [11, 12, 13]
        , BLEInternal.tunnelServerDomainId = 2
        , BLEInternal.advertisementSuffix = suffix
        }


-- Vectors from an independent Node/OpenSSL implementation of Chromium's
-- responder (RespondToHandshake): identity scalar 0x11..., initiator
-- ephemeral 0x22..., responder ephemeral 0x33..., QR secret 00..0f.

pskVector :: BS.ByteString
pskVector = hexBytes "769c519560f20a070eec52893cc9aa8a2a03a23bcbd3f2e815a315075712e9d1"


tunnelIdVector :: BS.ByteString
tunnelIdVector = hexBytes "de1d8150b45f03349b2b00a52e2e893e"


msg1Vector :: BS.ByteString
msg1Vector =
    hexBytes
        "04d65a93977caa3d1b081852ff57a79e465f1660577304baead505dd3a48589cf350185e895372df6221ea3a137557e473fddb6755f05bd507c3c533fce9c91285fe44d73f4f1f2546cccbde3868078f72"


responseVector :: BS.ByteString
responseVector =
    hexBytes
        "0451a7580833898ea1b183cbd7350a4099078c6ef1c1e18e970cd7683035f25e7d0110522712b0b5a7cff081685486984a94e6831edac46e7360fa9d834a7a81a193feb9acc0dc910664114ab275f2e617"


handshakeHashVector :: BS.ByteString
handshakeHashVector = hexBytes "ec0dd2006124c82efae9e50edd988a60c61f4411405822cfad38d1fbf48e7674"


postHandshakeVector :: BS.ByteString
postHandshakeVector = hexBytes "a10143010203"


sealedPostVector :: BS.ByteString
sealedPostVector =
    hexBytes
        "ca70f022245f88591ad158c10d9c35970f891d048e0b19832947dd84b53ef2aa97ae9b759db7aaf356d58749bc9a2487"


sealedDesktopVector :: BS.ByteString
sealedDesktopVector =
    hexBytes
        "a83ab4d98a9b657872ee1514cb3448685205a6bcfe1311069c8055f9bf6f1be53cab6013487819f534ccc43a6672817e"


scalarOf :: Word8 -> Maybe P256.Scalar
scalarOf byte = case P256.scalarFromBinary (BS.replicate 32 byte) of
    CryptoPassed scalar -> Just scalar
    CryptoFailed _ -> Nothing


failure :: Either e a -> Maybe e
failure = either Just (const Nothing)


flipLast :: BS.ByteString -> BS.ByteString
flipLast bytes = case BS.unsnoc bytes of
    Just (body, lastByte) -> BS.snoc body (lastByte + 1)
    Nothing -> bytes


-- * QR rendering


-- | The quiet-zoned module matrix, padded to an even number of rows.
expectedModules :: T.Text -> Maybe [[Bool]]
expectedModules uri = do
    image <- encodeText (defaultQRCodeOptions M) Iso8859_1 uri
    let
        matrix = toMatrix True False image :: [[Bool]]
        width = length matrix + 8
        quiet = replicate 4 (replicate width False)
        rows = quiet <> map (\row -> replicate 4 False <> row <> replicate 4 False) matrix <> quiet
    pure (if odd (length rows) then rows <> [replicate width False] else rows)


{- | Parse the rendered escapes back into module rows; Nothing if any cell
lacks an explicit foreground and background.
-}
renderedModules :: T.Text -> Maybe [[Bool]]
renderedModules image = concat <$> traverse line (T.lines image)
    where
        line text = do
            body <- T.stripSuffix "\ESC[0m" text
            cells <- parseCells body
            pure [map fst cells, map snd cells]
        parseCells text
            | T.null text = Just []
            | otherwise = do
                rest1 <- T.stripPrefix "\ESC[38;5;" text
                let
                    (top, rest2) = T.breakOn "m" rest1
                rest3 <- T.stripPrefix "m\ESC[48;5;" rest2
                let
                    (bottom, rest4) = T.breakOn "m" rest3
                rest5 <- T.stripPrefix "m\x2580" rest4
                topDark <- dark top
                bottomDark <- dark bottom
                ((topDark, bottomDark) :) <$> parseCells rest5
        dark "16" = Just True
        dark "231" = Just False
        dark _ = Nothing


colourCodes :: T.Text -> [T.Text]
colourCodes image =
    [ T.takeWhile (/= 'm') chunk
    | chunk <- drop 1 (T.splitOn ";5;" image)
    ]


-- * Helpers


run :: String -> Bool -> IO ()
run label condition =
    unless condition (ioError (userError ("FAIL: " <> label)))


runProperty :: String -> Property -> IO ()
runProperty label property = do
    result <- quickCheckWithResult stdArgs {maxSuccess = 1000} property
    unless (isSuccess result) (ioError (userError ("FAIL: " <> label)))


roundTrips :: Int -> Bool
roundTrips byteCount =
    let
        input = BS.pack (take byteCount (cycle [0 .. 255]))
    in
        digitDecode (digitEncode input) == Right input


arbitraryBytes :: Gen BS.ByteString
arbitraryBytes = do
    byteCount <- chooseInt (0, 128)
    BS.pack <$> vectorOf byteCount (arbitrary :: Gen Word8)


p256Curve :: Curve
p256Curve = getCurveByName SEC_p256r1


qrPayloadPrefix :: BS.ByteString
qrPayloadPrefix =
    BS.pack [0xa6, 0x00, 0x58, 0x21]
        <> hexBytes "036b17d1f2e12c4247f8bce6e563a440f277037d812deb33a0f4a13945d898c296"
        <> BS.pack [0x01, 0x50]
        <> BS.replicate 16 0x11
        <> BS.pack [0x02, 0x00, 0x03]


qrPayloadVector :: BS.ByteString
qrPayloadVector =
    qrPayloadPrefix <> BS.pack [0x01, 0x05, 0x62, 0x67, 0x61, 0x06, 0x81, 0x00]


qrPayloadMakeCredentialVector :: BS.ByteString
qrPayloadMakeCredentialVector =
    qrPayloadPrefix <> BS.pack [0x01, 0x05, 0x62, 0x6d, 0x63, 0x06, 0x81, 0x00]


qrPayloadWideVector :: BS.ByteString
qrPayloadWideVector =
    qrPayloadPrefix
        <> BS.pack [0x1a, 0x00, 0x01, 0x00, 0x00, 0x05, 0x62, 0x67, 0x61, 0x06, 0x81, 0x00]


qrPayloadMaxWordVector :: BS.ByteString
qrPayloadMaxWordVector =
    qrPayloadPrefix
        <> BS.singleton 0x1b
        <> BS.replicate 8 0xff
        <> BS.pack [0x05, 0x62, 0x67, 0x61, 0x06, 0x81, 0x00]


expectedQRMap :: T.Text -> [Word64] -> CBORValue
expectedQRMap flow channels =
    CBORMap
        [
            ( CBORUInt 0
            , CBORBytes (hexBytes "036b17d1f2e12c4247f8bce6e563a440f277037d812deb33a0f4a13945d898c296")
            )
        , (CBORUInt 1, CBORBytes (BS.replicate 16 0x11))
        , (CBORUInt 2, CBORUInt 0)
        , (CBORUInt 3, CBORUInt 1)
        , (CBORUInt 5, CBORText flow)
        , (CBORUInt 6, CBORArray (CBORUInt <$> channels))
        ]


generatedPayloadIsValid :: T.Text -> BS.ByteString -> Bool
generatedPayloadIsValid uri payload =
    T.isPrefixOf "FIDO:/" uri
        && BS.length payload == 70
        && BS.take 4 payload == BS.pack [0xa6, 0x00, 0x58, 0x21]
        && BS.take 1 (BS.drop 4 payload) `elem` [BS.singleton 0x02, BS.singleton 0x03]
        && BS.take 2 (BS.drop 37 payload) == BS.pack [0x01, 0x50]
        && BS.take 2 (BS.drop 55 payload) == BS.pack [0x02, 0x00]
        && BS.take 2 (BS.drop 57 payload) == BS.pack [0x03, 0x1a]
        && BS.take 5 (BS.drop 63 payload) == BS.pack [0x05, 0x62, 0x6d, 0x63, 0x06]
        && BS.drop 67 payload == BS.pack [0x06, 0x81, 0x00]


hexBytes :: String -> BS.ByteString
hexBytes [] = BS.empty
hexBytes (high : low : rest) =
    BS.cons
        (fromIntegral (digit high * 16 + digit low))
        (hexBytes rest)
hexBytes _ = BS.empty


digit :: Char -> Int
digit character
    | character >= '0' && character <= '9' = fromEnum character - fromEnum '0'
    | character >= 'a' && character <= 'f' = fromEnum character - fromEnum 'a' + 10
    | otherwise = 0
