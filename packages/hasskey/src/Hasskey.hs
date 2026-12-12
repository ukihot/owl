{- | Register and use passkeys on a phone from a native program, with no
browser and no web server of your own.

The phone scans a QR code, proves it is nearby over BLE, and talks to this
program through the standard PXP tunnel service, end-to-end encrypted. Every
result is verified here; nothing the phone or the network says is trusted
without checking.

@
main = do
    realm <- either (fail . show) pure =<< loadOrCreateRealm "realm" "myapp"
    let rp = realmRPId realm
    registered <- register defaultOptions rp "My app" user
    ...
    result <- authenticate defaultOptions rp [credential]
    case result of
        Right verified -> startSession verified
        Left failure -> print failure
@

Build the program with @-threaded@. This is the only public module:
the CTAP, PXP, WebAuthn and realm machinery behind it is internal, so
the verified path above is the only way in.

The QR code is a bearer secret: anyone who scans it can complete the
ceremony as the phone side, so show it only to the intended user and do
not log or persist it (the default renderer writes it to standard output,
which may itself be captured). Registration is not proof of possession:
showing the QR code is the registration authorization, and a credential
should be activated only after an assertion proves the phone holds it.
-}
module Hasskey
    ( -- * Ceremonies
      register
    , authenticate
    , authenticateChallenge
    , User (..)
    , HasskeyError (..)

      -- * Options
    , Options (..)
    , Progress (..)
    , defaultOptions

      -- * Results
    , StoredCredential (..)
    , VerifiedAssertion
    , verifiedCredential
    , verifiedSignCount
    , unauthenticatedUserId

      -- * Kept evidence
    , AssertionEvidence (..)
    , verifyEvidence
    , ES256Key
    , es256KeyBytes
    , es256KeyFromBytes

      -- * Relying-party identifiers
    , RPId
    , rpIdText
    , LocalRealm
    , realmApplication
    , realmUUID
    , mkLocalRealm
    , newLocalRealm
    , loadOrCreateRealm
    , parseRealmRPId
    , realmRPId
    , hasskeyTestRPId
    , thirdPartyRPId
    , RealmError (..)

      -- * Showing the QR code yourself
    , QRSession
    , qrSessionUri

      -- * Errors inside 'HasskeyError'
    , QRPayloadError (..)
    , QRRenderError (..)
    , BLEScanError (..)
    , BLEAdvertisementError (..)
    , TunnelError (..)
    , CTAPError (..)
    , VerifyError (..)
    )
where

import Crypto.Random (getRandomBytes)
import Data.ByteArray (constEq)
import Data.ByteString (ByteString)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)

import Data.ByteString qualified as BS

import Hasskey.CTAP
    ( CTAPError (..)
    , ES256Key
    , assertionCredentialId
    , decodeCTAPResponse
    , decodeGetAssertionResponse
    , decodeMakeCredentialResponse
    , encodeGetAssertion
    , encodeMakeCredential
    , es256KeyBytes
    , es256KeyFromBytes
    )
import Hasskey.PXP.BLE (BLEAdvertisementError (..))
import Hasskey.PXP.BLE.Scanner (BLEScanError (..), ScannedAdvertisement (..), scanPXPAdvertisement)
import Hasskey.PXP.QR
    ( QRChannel (WebSocketChannel)
    , QRFlow (..)
    , QRPayloadError (..)
    , QRSession
    , generateQRSession
    , mkQRConfig
    , qrSessionUri
    )
import Hasskey.PXP.QR.Terminal (QRRenderError (..), putQRSession)
import Hasskey.PXP.Tunnel (TunnelError (..), shutdownTunnel, transactCTAP, withTunnel)
import Hasskey.Realm
    ( LocalRealm
    , RPId
    , RealmError (..)
    , hasskeyTestRPId
    , loadOrCreateRealm
    , mkLocalRealm
    , newLocalRealm
    , parseRealmRPId
    , realmApplication
    , realmRPId
    , realmUUID
    , rpIdText
    , thirdPartyRPId
    )
import Hasskey.WebAuthn
    ( AssertionEvidence (..)
    , Ceremony (..)
    , StoredCredential (..)
    , VerifiedAssertion
    , VerifyError (..)
    , assertionEvidence
    , clientDataHash
    , unauthenticatedUserId
    , verifiedCredential
    , verifiedSignCount
    , verifyAssertion
    , verifyEvidence
    , verifyRegistration
    )


{- | The account the passkey is created for. The ID must not identify the
person outside this application: 1..64 random bytes (WebAuthn). An ID
outside that range is refused before any QR code is shown.
-}
data User = User {
    userId :: !ByteString
    , userName :: !Text
    , userDisplayName :: !Text
    }
    deriving stock (Eq, Show)


-- | Where a ceremony is; for status lines.
data Progress
    = WaitingForPhone
    | PhoneNearby
    | ChannelEstablished
    deriving stock (Eq, Show)


-- | How to show the QR code and report progress.
data Options = Options {
    -- Show the QR code; the default draws it on standard output.
    optionShowQR :: QRSession -> IO (Either QRRenderError ())
    , optionProgress :: Progress -> IO ()
    , optionProximityTimeout :: Int
    {- ^ Milliseconds to wait for the phone's BLE advertisement:
    1..600000 (10 minutes). Outside that range the ceremony is refused
    before any QR code is shown.
    -}
    }


-- | Draw the QR on standard output, report nothing, wait 120 s for the phone.
defaultOptions :: Options
defaultOptions =
    Options {
        optionShowQR = putQRSession
        , optionProgress = const (pure ())
        , optionProximityTimeout = 120_000
        }


-- | Why a ceremony ended without a result. Nothing is retried silently.
data HasskeyError
    = QRConfigurationFailed QRPayloadError
    | QRDisplayFailed QRRenderError
    | ProximityFailed BLEScanError
    | ChannelFailed TunnelError
    | AuthenticatorFailed CTAPError
    | VerificationFailed VerifyError
    | {- | 'optionProximityTimeout' outside 1..600000 ms; refused before
      the QR code is shown.
      -}
      InvalidProximityTimeout Int
    | -- | 'userId' outside 1..64 bytes; refused before the QR code is shown.
      InvalidUserIdLength Int
    | {- | Caller-supplied challenge shorter than 16 bytes; refused before
      the QR code is shown.
      -}
      InvalidChallengeLength Int
    | {- | No stored credential matches the RP ID; refused before the QR
      code is shown.
      -}
      NoMatchingCredentials
    deriving stock (Eq, Show)


{- | Create a discoverable ES256 passkey with user verification on the phone
and return its public part, to be stored by the application.

Whoever scans the QR code and approves on their phone becomes the holder
of this credential: showing the QR code is the registration
authorization, and the response is not proof of possession (nothing in it
is signed by the new key, and no attestation is verified). Activate the
credential only after a successful 'authenticate' with it.
-}
register :: Options -> RPId -> Text -> User -> IO (Either HasskeyError StoredCredential)
register options rpId rpName user
    | userIdLength < 1 || userIdLength > 64 =
        pure (Left (InvalidUserIdLength userIdLength))
    | otherwise = do
        challenge <- getRandomBytes 32
        let
            cdh = clientDataHash Create rpId challenge
            request =
                encodeMakeCredential
                    rpId
                    rpName
                    (userId user)
                    (userName user)
                    (userDisplayName user)
                    cdh
        exchanged <- exchange options MakeCredential request
        pure $ do
            response <- exchanged
            registration <-
                firstLeft
                    AuthenticatorFailed
                    (decodeCTAPResponse response >>= decodeMakeCredentialResponse)
            firstLeft VerificationFailed (verifyRegistration rpId (userId user) registration)
    where
        userIdLength = BS.length (userId user)


{- | Ask the phone to sign a fresh challenge with one of the credentials and
verify the result. Only a 'VerifiedAssertion' means success.
-}
authenticate :: Options -> RPId -> [StoredCredential] -> IO (Either HasskeyError VerifiedAssertion)
authenticate options rpId credentials = do
    challenge <- getRandomBytes 32
    fmap fst <$> authenticateChallenge options rpId challenge credentials


{- | Like 'authenticate', with the challenge given by the caller (e.g. a
digest of what the user approves) and the 'AssertionEvidence' returned for
'verifyEvidence' to check again later. The challenge must be at least 16
bytes; shorter ones are refused before any QR code is shown. Beyond that,
freshness and uniqueness are the caller's responsibility: the challenge
must be unique to what is approved, and a reused challenge allows replay.
('authenticate' instead draws a fresh 32-byte challenge itself.)
-}
authenticateChallenge
    :: Options
    -> RPId
    -> ByteString
    -> [StoredCredential]
    -> IO (Either HasskeyError (VerifiedAssertion, AssertionEvidence))
authenticateChallenge options rpId challenge credentials
    | BS.length challenge < 16 =
        pure (Left (InvalidChallengeLength (BS.length challenge)))
    | null candidates = pure (Left NoMatchingCredentials)
    | otherwise = do
        exchanged <- exchange options GetAssertion request
        pure $ do
            response <- exchanged
            assertion <-
                firstLeft
                    AuthenticatorFailed
                    (decodeCTAPResponse response >>= decodeGetAssertionResponse)
            credential <-
                firstLeft VerificationFailed (pick candidates (assertionCredentialId assertion))
            verified <- firstLeft VerificationFailed (verifyAssertion credential cdh assertion)
            pure (verified, assertionEvidence credential challenge assertion)
    where
        cdh = clientDataHash Get rpId challenge
        candidates = filter ((== rpId) . storedRPId) credentials
        request = encodeGetAssertion rpId cdh (map storedCredentialId candidates)
        -- CTAP may omit the credential ID when the allow list had one entry.
        pick [only] Nothing = Right only
        pick offered (Just returned) =
            case filter (constEq returned . storedCredentialId) offered of
                credential : _ -> Right credential
                [] -> Left UnexpectedCredential
        pick _ Nothing = Left UnexpectedCredential


-- | QR, BLE proximity, tunnel and handshake; one CTAP request, then shutdown.
exchange :: Options -> QRFlow -> ByteString -> IO (Either HasskeyError ByteString)
exchange options flow request
    | optionProximityTimeout options < 1
        || optionProximityTimeout options > 600_000 =
        pure (Left (InvalidProximityTimeout (optionProximityTimeout options)))
    | otherwise = case mkQRConfig flow (WebSocketChannel :| []) of
        Left failure -> pure (Left (QRConfigurationFailed failure))
        Right config ->
            generateQRSession config >>= \case
                Left failure -> pure (Left (QRConfigurationFailed failure))
                Right session ->
                    optionShowQR options session >>= \case
                        Left failure -> pure (Left (QRDisplayFailed failure))
                        Right () -> do
                            optionProgress options WaitingForPhone
                            scanPXPAdvertisement session (optionProximityTimeout options) >>= \case
                                Left failure -> pure (Left (ProximityFailed failure))
                                Right scanned -> do
                                    optionProgress options PhoneNearby
                                    result <- withTunnel session (scannedAdvertisement scanned) $ \tunnel -> do
                                        optionProgress options ChannelEstablished
                                        response <- transactCTAP tunnel request
                                        _ <- shutdownTunnel tunnel
                                        pure response
                                    pure (firstLeft ChannelFailed (result >>= id))


firstLeft :: (e -> e') -> Either e a -> Either e' a
firstLeft f = either (Left . f) Right
