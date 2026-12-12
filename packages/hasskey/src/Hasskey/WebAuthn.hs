{- | Relying-party checks of what a phone returned, done in Haskell and never
delegated to the authenticator or the OS (WebAuthn L3 §7.1 / §7.2, adapted to
a native client: there is no web origin).

The client data is hasskey's own JSON with the WebAuthn field order; its hash
binds the one-time challenge, the ceremony type and the RP ID.
-}
module Hasskey.WebAuthn
    ( Ceremony (..)
    , VerifyError (..)
    , StoredCredential (..)
    , VerifiedAssertion
    , verifiedCredential
    , verifiedSignCount
    , unauthenticatedUserId
    , clientDataJSON
    , escapeJSONString
    , clientDataHash
    , verifyRegistration
    , verifyAssertion

      -- * Kept assertions
    , AssertionEvidence (..)
    , assertionEvidence
    , verifyEvidence
    )
where

import Control.Monad (guard)
import Crypto.Hash (SHA256 (..), hashWith)
import Crypto.PubKey.ECC.Types (CurveName (SEC_p256r1), getCurveByName)
import Data.Bits (shiftL, (.&.), (.|.))
import Data.ByteArray (constEq, convert)
import Data.ByteArray.Encoding (Base (Base64URLUnpadded), convertToBase)
import Data.ByteString (ByteString)
import Data.Char (ord)
import Data.Text (Text)
import Data.Word (Word32)

import Crypto.PubKey.ECC.ECDSA qualified as ECDSA
import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Hasskey.CTAP
    ( Assertion (..)
    , AttestedCredential (..)
    , AuthenticatorData (..)
    , ES256Key
    , Registration (..)
    , es256KeyPoint
    , flagUserPresent
    , flagUserVerified
    , parseAuthenticatorData
    )
import Hasskey.Realm (RPId, rpIdText)


-- | Registration (@webauthn.create@) or authentication (@webauthn.get@).
data Ceremony = Create | Get
    deriving stock (Eq, Show)


-- | Why a registration or assertion was refused.
data VerifyError
    = RPIdHashMismatch
    | UserNotPresent
    | UserNotVerified
    | MissingAttestedCredential
    | UnexpectedCredential
    | MalformedSignature
    | SignatureInvalid
    | -- | Kept client data is not the one this challenge and RP ID produce.
      ClientDataMismatch
    | -- | Kept authenticator data does not parse.
      MalformedAuthenticatorData
    | {- | Registration attestation format other than @"none"@. hasskey asks
      for no attestation and verifies none, so any other format is refused
      rather than silently ignored.
      -}
      UnsupportedAttestationFormat Text
    | -- | Attested credential ID outside 1..1023 bytes (WebAuthn §6.1).
      InvalidCredentialIdLength Int
    | -- | User handle outside 1..64 bytes (WebAuthn §6.1); the field is its length.
      InvalidUserHandleLength Int
    | {- | The assertion claimed a user handle different from the one stored
      with the credential. The claimed handle is not signed, so a mismatch
      means the authenticator is not answering for the stored account.
      -}
      UnexpectedUserId
    | -- | Challenge shorter than 16 bytes; the field is its length.
      ChallengeTooShort Int
    deriving stock (Eq, Show)


-- | What the relying party keeps after registration (public data only).
data StoredCredential = StoredCredential {
    storedRPId :: !RPId
    , storedCredentialId :: !ByteString
    , storedKey :: !ES256Key
    , storedUserId :: !(Maybe ByteString)
    {- ^ The user handle the credential was registered for, if known.
    'register' always records it; credentials stored by older versions
    may not have it ('Nothing'). It lets the application match a
    credential back to its account, and 'verifyAssertion' refuses an
    assertion claiming a different handle.
    -}
    }
    deriving stock (Eq, Show)


-- | Only 'verifyAssertion' makes one: holding it means the signature checked.
data VerifiedAssertion = VerifiedAssertion {
    -- The credential that signed.
    verifiedCredential :: !StoredCredential
    , verifiedSignCount :: !Word32
    -- ^ The authenticator's counter (0 for synced passkeys).
    , unauthenticatedUserId :: !(Maybe ByteString)
    {- ^ The user handle the phone claimed, if it returned one.
    __Not authenticated:__ the user handle is not covered by the
    assertion signature, so this is whatever the authenticator chose to
    send. Never use it to decide which account signed in; that is
    'verifiedCredential'. (When the credential has a 'storedUserId',
    a differing claim is refused instead of reported.)
    -}
    }
    deriving stock (Eq, Show)


{- | @{"type":…,"challenge":…,"origin":"hasskey:<rpId>","crossOrigin":false}@

The RP ID is JSON-escaped even though every RP ID hasskey constructs is
already free of quotes, backslashes and control characters: the client
data must stay exactly one JSON object whatever it is given.
-}
clientDataJSON :: Ceremony -> RPId -> ByteString -> ByteString
clientDataJSON ceremony rpId challenge =
    "{\"type\":\""
        <> (case ceremony of Create -> "webauthn.create"; Get -> "webauthn.get")
        <> "\",\"challenge\":\""
        <> convertToBase Base64URLUnpadded challenge
        <> "\",\"origin\":\"hasskey:"
        <> TE.encodeUtf8 (escapeJSONString (rpIdText rpId))
        <> "\",\"crossOrigin\":false}"


-- | Escape a string for inclusion inside a JSON string literal.
escapeJSONString :: Text -> Text
escapeJSONString = T.concatMap escape
    where
        escape = \case
            '"' -> "\\\""
            '\\' -> "\\\\"
            '\n' -> "\\n"
            '\r' -> "\\r"
            '\t' -> "\\t"
            '\b' -> "\\b"
            '\f' -> "\\f"
            c
                | ord c < 0x20 -> "\\u" <> T.pack (pad (hex (ord c)))
                | otherwise -> T.singleton c
        hex 0 = "0"
        hex n = go n ""
            where
                go 0 acc = acc
                go m acc = go (m `div` 16) (digit (m `mod` 16) : acc)
                digit d
                    | d < 10 = toEnum (fromEnum '0' + d)
                    | otherwise = toEnum (fromEnum 'a' + d - 10)
        pad digits = replicate (4 - length digits) '0' <> digits


-- | SHA-256 of 'clientDataJSON'; what the authenticator signs over.
clientDataHash :: Ceremony -> RPId -> ByteString -> ByteString
clientDataHash ceremony rpId = sha256 . clientDataJSON ceremony rpId


{- | Accept a new credential: attestation format @"none"@, RP ID hash, user
presence and verification, a credential ID of 1..1023 bytes and an ES256
key.

This is not proof of possession and not attestation: nothing in a
registration response is signed by the new key, and hasskey verifies no
attestation statement. Showing the QR code is the registration
authorization, and the credential should be activated only after a later
assertion proves the phone holds the private key.
-}
verifyRegistration :: RPId -> ByteString -> Registration -> Either VerifyError StoredCredential
verifyRegistration rpId userId registration = do
    if BS.length userId >= 1 && BS.length userId <= 64
        then Right ()
        else Left (InvalidUserHandleLength (BS.length userId))
    if registrationFormat registration == "none"
        then Right ()
        else Left (UnsupportedAttestationFormat (registrationFormat registration))
    checkFlags rpId authData
    case authAttested authData of
        Nothing -> Left MissingAttestedCredential
        Just credential
            | credentialIdLength < 1 || credentialIdLength > 1023 ->
                Left (InvalidCredentialIdLength credentialIdLength)
            | otherwise ->
                Right
                    (StoredCredential rpId (attestedCredentialId credential) (attestedKey credential) (Just userId))
            where
                credentialIdLength = BS.length (attestedCredentialId credential)
    where
        authData = registrationAuthData registration


{- | Verify an assertion for a stored credential and this transaction's
client-data hash. The signature covers @authenticatorData || clientDataHash@.
The counter is reported, not enforced: synced passkeys keep it at 0.
-}
verifyAssertion
    :: StoredCredential -> ByteString -> Assertion -> Either VerifyError VerifiedAssertion
verifyAssertion stored expectedClientDataHash assertion = do
    let
        authData = assertionAuthData assertion
    case assertionCredentialId assertion of
        Just credentialId
            | not (constEq credentialId (storedCredentialId stored)) -> Left UnexpectedCredential
        _ -> Right ()
    case (storedUserId stored, assertionUserId assertion) of
        (Just expected, Just claimed)
            | not (constEq claimed expected) -> Left UnexpectedUserId
        _ -> Right ()
    checkFlags (storedRPId stored) authData
    signature <-
        maybe (Left MalformedSignature) Right (parseDERSignature (assertionSignature assertion))
    let
        publicKey = ECDSA.PublicKey (getCurveByName SEC_p256r1) (es256KeyPoint (storedKey stored))
        signed = authDataBytes authData <> expectedClientDataHash
    if ECDSA.verify SHA256 publicKey signature signed
        then Right (VerifiedAssertion stored (authSignCount authData) (assertionUserId assertion))
        else Left SignatureInvalid


{- | The raw bytes of a verified assertion, kept so that anyone holding the
stored credential and the challenge can check it again later, without the
phone. All of it is public.
-}
data AssertionEvidence = AssertionEvidence {
    evidenceCredentialId :: !ByteString
    , evidenceAuthenticatorData :: !ByteString
    , evidenceClientDataJSON :: !ByteString
    , evidenceSignature :: !ByteString
    -- ^ ES256, DER.
    }
    deriving stock (Eq, Show)


-- | The evidence of an assertion made for this challenge.
assertionEvidence :: StoredCredential -> ByteString -> Assertion -> AssertionEvidence
assertionEvidence stored challenge assertion =
    AssertionEvidence {
        evidenceCredentialId = storedCredentialId stored
        , evidenceAuthenticatorData = authDataBytes (assertionAuthData assertion)
        , evidenceClientDataJSON = clientDataJSON Get (storedRPId stored) challenge
        , evidenceSignature = assertionSignature assertion
        }


{- | Check kept evidence against the stored credential and the challenge it
should answer: the client data must be exactly the one this challenge and the
credential's RP ID produce, then every check of 'verifyAssertion' applies.
The user handle is not kept, so 'unauthenticatedUserId' is 'Nothing'. A challenge
shorter than 16 bytes is refused ('ChallengeTooShort'); uniqueness of the
challenge is the caller's responsibility.
-}
verifyEvidence
    :: StoredCredential -> ByteString -> AssertionEvidence -> Either VerifyError VerifiedAssertion
verifyEvidence stored challenge evidence
    | BS.length challenge < 16 = Left (ChallengeTooShort (BS.length challenge))
    | not (constEq (evidenceClientDataJSON evidence) (clientDataJSON Get (storedRPId stored) challenge)) =
        Left ClientDataMismatch
    | otherwise = do
        authData <-
            either
                (const (Left MalformedAuthenticatorData))
                Right
                (parseAuthenticatorData (evidenceAuthenticatorData evidence))
        verifyAssertion
            stored
            (sha256 (evidenceClientDataJSON evidence))
            Assertion {
                assertionCredentialId = Just (evidenceCredentialId evidence)
                , assertionAuthData = authData
                , assertionSignature = evidenceSignature evidence
                , assertionUserId = Nothing
                }


checkFlags :: RPId -> AuthenticatorData -> Either VerifyError ()
checkFlags rpId authData
    | not (constEq (authRPIdHash authData) (sha256 (TE.encodeUtf8 (rpIdText rpId)))) =
        Left RPIdHashMismatch
    | not (flagUserPresent authData) = Left UserNotPresent
    | not (flagUserVerified authData) = Left UserNotVerified
    | otherwise = Right ()


{- | Strict DER (X.690 §8.3, §10.1): SEQUENCE { INTEGER r, INTEGER s } with
short lengths and minimal two's-complement contents. A leading zero is
allowed only as sign padding before a byte with its high bit set; a set
high bit without it is a negative number and is refused.
-}
parseDERSignature :: ByteString -> Maybe ECDSA.Signature
parseDERSignature bytes = do
    (0x30, rest) <- BS.uncons bytes
    (len, body) <- BS.uncons rest
    guard (fromIntegral len == BS.length body && len .&. 0x80 == 0)
    (r, afterR) <- derInteger body
    (s, afterS) <- derInteger afterR
    guard (BS.null afterS && r > 0 && s > 0)
    pure (ECDSA.Signature r s)
    where
        derInteger input = do
            (0x02, rest) <- BS.uncons input
            (len, body) <- BS.uncons rest
            guard (len .&. 0x80 == 0 && fromIntegral len <= BS.length body)
            let
                (value, remaining) = BS.splitAt (fromIntegral len) body
            (first, tailBytes) <- BS.uncons value
            guard (first .&. 0x80 == 0)
            guard (first /= 0 || maybe False ((>= 0x80) . fst) (BS.uncons tailBytes))
            pure (BS.foldl' (\acc b -> (acc `shiftL` 8) .|. fromIntegral b) 0 value, remaining)


sha256 :: ByteString -> ByteString
sha256 = convert . hashWith SHA256
