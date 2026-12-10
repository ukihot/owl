{- | CTAP 2.x authenticatorMakeCredential (0x01) and authenticatorGetAssertion
(0x02) messages, authenticator data and ES256 COSE keys.

Requests are encoded in CTAP2 canonical CBOR (keys sorted; integer keys
ascending, text keys shorter first then bytewise). Responses are untrusted:
every field is checked for type and length, and nothing is verified here
(see "Hasskey.WebAuthn").
-}
module Hasskey.CTAP
    ( CTAPError (..)
    , AuthenticatorData (..)
    , AttestedCredential (..)
    , ES256Key
    , Assertion (..)
    , Registration (..)
    , es256KeyFromBytes
    , es256KeyBytes
    , es256KeyPoint
    , encodeMakeCredential
    , encodeGetAssertion
    , decodeCTAPResponse
    , decodeMakeCredentialResponse
    , decodeGetAssertionResponse
    , parseAuthenticatorData
    , flagUserPresent
    , flagUserVerified
    )
where

import Codec.CBOR.Read (deserialiseFromBytes)
import Codec.CBOR.Term (Term (..), decodeTerm, encodeTerm)
import Codec.CBOR.Write (toStrictByteString)
import Control.Monad ((<=<))
import Crypto.PubKey.ECC.Types (CurveName (SEC_p256r1), Point (..), getCurveByName)
import Data.Bits (shiftL, testBit, (.|.))
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Word (Word32, Word8)

import Crypto.PubKey.ECC.Prim qualified as ECC
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL

import Hasskey.Realm (RPId, rpIdText)


-- | Why a CTAP response could not be used.
data CTAPError
    = CTAPStatus Word8
    | EmptyCTAPResponse
    | MalformedCBOR String
    | MissingField Text
    | InvalidField Text
    | TrailingBytes Int
    | UnsupportedCredentialKey
    deriving stock (Eq, Show)


-- | A validated uncompressed P-256 public key (COSE alg -7).
newtype ES256Key = ES256Key ByteString
    deriving stock (Eq, Show)


-- | Accept 64 bytes (X || Y) only if they are a point on P-256.
es256KeyFromBytes :: ByteString -> Maybe ES256Key
es256KeyFromBytes bytes
    | BS.length bytes /= 64 = Nothing
    | ECC.isPointValid (getCurveByName SEC_p256r1) (toPoint bytes) = Just (ES256Key bytes)
    | otherwise = Nothing


-- | The 64 bytes X || Y.
es256KeyBytes :: ES256Key -> ByteString
es256KeyBytes (ES256Key bytes) = bytes


-- | The key as a curve point.
es256KeyPoint :: ES256Key -> Point
es256KeyPoint (ES256Key bytes) = toPoint bytes


toPoint :: ByteString -> Point
toPoint bytes =
    let
        (x, y) = BS.splitAt 32 bytes
    in
        Point (integer x) (integer y)
    where
        integer = BS.foldl' (\acc b -> (acc `shiftL` 8) .|. fromIntegral b) 0


-- | The new credential inside registration authenticator data.
data AttestedCredential = AttestedCredential
    { attestedAAGUID :: !ByteString
    , attestedCredentialId :: !ByteString
    , attestedKey :: !ES256Key
    }
    deriving stock (Eq, Show)


-- | WebAuthn §6.1 authenticator data; the raw bytes are kept for signing.
data AuthenticatorData = AuthenticatorData
    { authDataBytes :: !ByteString
    , authRPIdHash :: !ByteString
    , authFlags :: !Word8
    , authSignCount :: !Word32
    , authAttested :: !(Maybe AttestedCredential)
    }
    deriving stock (Eq, Show)


-- | Flags UP (bit 0) and UV (bit 2).
flagUserPresent, flagUserVerified :: AuthenticatorData -> Bool
flagUserPresent = (`testBit` 0) . authFlags
flagUserVerified = (`testBit` 2) . authFlags


-- | A makeCredential response, not yet verified.
data Registration = Registration
    { registrationFormat :: !Text
    , registrationAuthData :: !AuthenticatorData
    }
    deriving stock (Eq, Show)


-- | A getAssertion response, not yet verified.
data Assertion = Assertion
    { assertionCredentialId :: !(Maybe ByteString)
    , assertionAuthData :: !AuthenticatorData
    , assertionSignature :: !ByteString
    , assertionUserId :: !(Maybe ByteString)
    }
    deriving stock (Eq, Show)


{- | Command byte 0x01 and its parameters: a discoverable ES256 credential
with user verification.
-}
encodeMakeCredential
    :: RPId -> Text -> ByteString -> Text -> Text -> ByteString -> ByteString
encodeMakeCredential rpId rpName userId userName userDisplayName clientDataHash =
    BS.cons 0x01 . toStrictByteString . encodeTerm $
        TMap
            [ (TInt 1, TBytes clientDataHash)
            , (TInt 2, TMap [(TString "id", TString (rpIdText rpId)), (TString "name", TString rpName)])
            ,
                ( TInt 3
                , TMap
                    [ (TString "id", TBytes userId)
                    , (TString "name", TString userName)
                    , (TString "displayName", TString userDisplayName)
                    ]
                )
            , (TInt 4, TList [TMap [(TString "alg", TInt (-7)), (TString "type", TString "public-key")]])
            , (TInt 7, TMap [(TString "rk", TBool True), (TString "uv", TBool True)])
            ]


-- | Command byte 0x02 and its parameters, with user verification.
encodeGetAssertion :: RPId -> ByteString -> [ByteString] -> ByteString
encodeGetAssertion rpId clientDataHash allowed =
    BS.cons 0x02 . toStrictByteString . encodeTerm . TMap $
        [ (TInt 1, TString (rpIdText rpId))
        , (TInt 2, TBytes clientDataHash)
        ]
            <> [ ( TInt 3
                 , TList
                    [ TMap [(TString "id", TBytes credentialId), (TString "type", TString "public-key")]
                    | credentialId <- allowed
                    ]
                 )
               | not (null allowed)
               ]
            <> [(TInt 5, TMap [(TString "up", TBool True), (TString "uv", TBool True)])]


-- | Split a status byte from the response; only 0x00 carries a body.
decodeCTAPResponse :: ByteString -> Either CTAPError Term
decodeCTAPResponse response = case BS.uncons response of
    Nothing -> Left EmptyCTAPResponse
    Just (0, body) -> decodeWhole body
    Just (status, _) -> Left (CTAPStatus status)


-- | Read the fields of a makeCredential response (keys 1–2).
decodeMakeCredentialResponse :: Term -> Either CTAPError Registration
decodeMakeCredentialResponse term = do
    fields <- asMap "response" term
    format <- required "fmt" 1 fields >>= asText "fmt"
    authBytes <- required "authData" 2 fields >>= asBytes "authData"
    authData <- parseAuthenticatorData authBytes
    pure (Registration format authData)


-- | Read the fields of a getAssertion response (keys 1–4).
decodeGetAssertionResponse :: Term -> Either CTAPError Assertion
decodeGetAssertionResponse term = do
    fields <- asMap "response" term
    credentialId <- traverse (credentialIdOf <=< asMap "credential") (lookupInt 1 fields)
    authBytes <- required "authData" 2 fields >>= asBytes "authData"
    authData <- parseAuthenticatorData authBytes
    signature <- required "signature" 3 fields >>= asBytes "signature"
    userId <-
        traverse
            (\user -> asMap "user" user >>= lookupText "id" "user.id" >>= asBytes "user.id")
            (lookupInt 4 fields)
    pure (Assertion credentialId authData signature userId)
    where
        credentialIdOf descriptor = lookupText "id" "credential.id" descriptor >>= asBytes "credential.id"


{- | Parse authenticator data: RP ID hash, flags, big-endian counter, then
attested credential data (flag AT) and extensions (flag ED). Nothing may
follow.
-}
parseAuthenticatorData :: ByteString -> Either CTAPError AuthenticatorData
parseAuthenticatorData bytes
    | BS.length bytes < 37 = Left (InvalidField "authData")
    | otherwise = do
        let
            (rpIdHash, rest1) = BS.splitAt 32 bytes
            flags = BS.index rest1 0
            counter = BS.foldl' (\acc b -> (acc `shiftL` 8) .|. fromIntegral b) 0 (BS.take 4 (BS.drop 1 rest1))
            rest2 = BS.drop 5 rest1
        (attested, rest3) <-
            if testBit flags 6
                then do
                    (credential, rest) <- parseAttested rest2
                    pure (Just credential, rest)
                else pure (Nothing, rest2)
        rest4 <-
            if testBit flags 7
                then snd <$> decodePrefix rest3
                else pure rest3
        if BS.null rest4
            then pure (AuthenticatorData bytes rpIdHash flags counter attested)
            else Left (TrailingBytes (BS.length rest4))


parseAttested :: ByteString -> Either CTAPError (AttestedCredential, ByteString)
parseAttested bytes
    | BS.length bytes < 18 = Left (InvalidField "attestedCredentialData")
    | otherwise = do
        let
            (aaguid, rest1) = BS.splitAt 16 bytes
            idLength = fromIntegral (BS.index rest1 0) * 256 + fromIntegral (BS.index rest1 1)
            rest2 = BS.drop 2 rest1
        if BS.length rest2 < idLength
            then Left (InvalidField "credentialId")
            else do
                let
                    (credentialId, rest3) = BS.splitAt idLength rest2
                (coseKey, rest4) <- decodePrefix rest3
                key <- parseCOSEKey coseKey
                pure (AttestedCredential aaguid credentialId key, rest4)


-- | Only EC2 / P-256 / ES256: {1: 2, 3: -7, -1: 1, -2: x, -3: y}.
parseCOSEKey :: Term -> Either CTAPError ES256Key
parseCOSEKey term = do
    fields <- asMap "credentialPublicKey" term
    let
        intField key = lookupInt key fields >>= termInteger
    case (intField 1, intField 3, intField (-1), lookupInt (-2) fields, lookupInt (-3) fields) of
        (Just 2, Just (-7), Just 1, Just (TBytes x), Just (TBytes y))
            | BS.length x == 32
            , BS.length y == 32
            , Just key <- es256KeyFromBytes (x <> y) ->
                Right key
        _ -> Left UnsupportedCredentialKey


decodeWhole :: ByteString -> Either CTAPError Term
decodeWhole bytes = do
    (term, rest) <- decodePrefix bytes
    if BS.null rest then Right term else Left (TrailingBytes (BS.length rest))


decodePrefix :: ByteString -> Either CTAPError (Term, ByteString)
decodePrefix bytes = case deserialiseFromBytes decodeTerm (BL.fromStrict bytes) of
    Left failure -> Left (MalformedCBOR (show failure))
    Right (rest, term) -> Right (term, BL.toStrict rest)


asMap :: Text -> Term -> Either CTAPError [(Term, Term)]
asMap _ (TMap fields) = Right fields
asMap name _ = Left (InvalidField name)


asBytes :: Text -> Term -> Either CTAPError ByteString
asBytes _ (TBytes bytes) = Right bytes
asBytes name _ = Left (InvalidField name)


asText :: Text -> Term -> Either CTAPError Text
asText _ (TString text) = Right text
asText name _ = Left (InvalidField name)


termInteger :: Term -> Maybe Integer
termInteger = \case
    TInt n -> Just (toInteger n)
    TInteger n -> Just n
    _ -> Nothing


lookupInt :: Integer -> [(Term, Term)] -> Maybe Term
lookupInt key fields = lookup (Just key) [(termInteger k, v) | (k, v) <- fields]


lookupText :: Text -> Text -> [(Term, Term)] -> Either CTAPError Term
lookupText key name fields =
    maybe (Left (MissingField name)) Right (lookup (TString key) fields)


required :: Text -> Integer -> [(Term, Term)] -> Either CTAPError Term
required name key fields = maybe (Left (MissingField name)) Right (lookupInt key fields)
