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
    , maxCTAPResponseBytes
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
import Data.Bits (shiftL, shiftR, testBit, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.Foldable (traverse_)
import Data.List (sort)
import Data.Text (Text)
import Data.Word (Word32, Word64, Word8)

import Crypto.PubKey.ECC.Prim qualified as ECC
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Text.Lazy qualified as TL

import Hasskey.Realm (RPId, rpIdText)


-- | Why a CTAP response could not be used.
data CTAPError
    = CTAPStatus Word8
    | EmptyCTAPResponse
    | {- | The response (status byte included) is longer than
      'maxCTAPResponseBytes'; the field is its length.
      -}
      ResponseTooLarge Int
    | MalformedCBOR String
    | -- | A CBOR map repeats a key, at any nesting level.
      DuplicateMapKey
    | {- | Indefinite-length CBOR (maps, arrays, byte or text strings, or a
      stray break) is not accepted; CTAP uses definite lengths.
      -}
      IndefiniteLengthCBOR
    | -- | CBOR nesting deeper than 32 levels.
      CBORNestingTooDeep
    | MissingField Text
    | InvalidField Text
    | TrailingBytes Int
    | UnsupportedCredentialKey
    deriving stock (Eq, Show)


{- | Largest CTAP response accepted, status byte included: 64 KiB. A
makeCredential or getAssertion response is a few hundred bytes (the
credential ID alone is at most 1023 bytes); 64 KiB leaves ample room for
extensions while bounding what an untrusted phone can make this process
allocate and parse.
-}
maxCTAPResponseBytes :: Int
maxCTAPResponseBytes = 65_536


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
data AttestedCredential = AttestedCredential {
    attestedAAGUID :: !ByteString
    , attestedCredentialId :: !ByteString
    , attestedKey :: !ES256Key
    }
    deriving stock (Eq, Show)


-- | WebAuthn §6.1 authenticator data; the raw bytes are kept for signing.
data AuthenticatorData = AuthenticatorData {
    authDataBytes :: !ByteString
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
data Registration = Registration {
    registrationFormat :: !Text
    , registrationAuthData :: !AuthenticatorData
    }
    deriving stock (Eq, Show)


-- | A getAssertion response, not yet verified.
data Assertion = Assertion {
    assertionCredentialId :: !(Maybe ByteString)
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


{- | Split a status byte from the response; only 0x00 carries a body. The
body must be one definite-length CBOR item of at most
'maxCTAPResponseBytes' in total, nested at most 32 levels, with no
duplicate map keys anywhere inside it.
-}
decodeCTAPResponse :: ByteString -> Either CTAPError Term
decodeCTAPResponse response
    | BS.length response > maxCTAPResponseBytes =
        Left (ResponseTooLarge (BS.length response))
    | otherwise = case BS.uncons response of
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
        -- The descriptor type, when present, must be "public-key". CTAP
        -- allows omitting it in a getAssertion response, so absence is
        -- accepted; a present-but-wrong type is not.
        credentialIdOf descriptor = do
            case lookup (TString "type") descriptor of
                Nothing -> Right ()
                Just (TString "public-key") -> Right ()
                Just _ -> Left (InvalidField "credential.type")
            lookupText "id" "credential.id" descriptor >>= asBytes "credential.id"


{- | Parse authenticator data: RP ID hash, flags, big-endian counter, then
attested credential data (flag AT) and extensions (flag ED). Nothing may
follow.
-}
parseAuthenticatorData :: ByteString -> Either CTAPError AuthenticatorData
parseAuthenticatorData bytes
    | BS.length bytes > maxCTAPResponseBytes = Left (InvalidField "authData")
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
        if idLength < 1 || idLength > 1023 || BS.length rest2 < idLength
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


{- | Decode one CBOR item from the front. A structural scan runs first, so
indefinite lengths and nesting beyond 32 levels are refused before the
recursive decoder sees them; duplicate map keys are refused afterwards,
on the decoded term, so differently-encoded equal keys (1 and 0x18 0x01)
still count as duplicates.
-}
decodePrefix :: ByteString -> Either CTAPError (Term, ByteString)
decodePrefix bytes = do
    _ <- scanCBORItem 1 bytes
    case deserialiseFromBytes decodeTerm (BL.fromStrict bytes) of
        Left failure -> Left (MalformedCBOR (show failure))
        Right (rest, term) -> do
            checkDuplicateKeys term
            Right (term, BL.toStrict rest)


-- | Deepest CBOR nesting accepted; real CTAP responses nest about five deep.
maxCBORDepth :: Int
maxCBORDepth = 32


{- | Walk one CBOR item's structure and return what follows it. Only the
shape is checked here (lengths, nesting, definite forms); values are the
decoder's job. Recursion is bounded by 'maxCBORDepth', and the item loop
is a tail call, so hostile input cannot overflow the stack.
-}
scanCBORItem :: Int -> ByteString -> Either CTAPError ByteString
scanCBORItem depth bytes
    | depth > maxCBORDepth = Left CBORNestingTooDeep
    | otherwise = case BS.uncons bytes of
        Nothing -> Left (MalformedCBOR "truncated CBOR")
        Just (initial, rest)
            | additionalInfo == 31 -> Left IndefiniteLengthCBOR
            | additionalInfo >= 28 -> Left (MalformedCBOR "reserved additional information")
            | otherwise -> do
                (argument, afterArgument) <- scanArgument additionalInfo rest
                case majorType of
                    2 -> skipBytes argument afterArgument
                    3 -> skipBytes argument afterArgument
                    4 -> scanCBORItems depth argument afterArgument
                    5 -> scanCBORItems depth (2 * argument) afterArgument
                    6 -> scanCBORItem (depth + 1) afterArgument
                    _ -> Right afterArgument
            where
                majorType = initial `shiftR` 5
                additionalInfo = initial .&. 0x1f
    where
        skipBytes count input
            | count > toInteger (BS.length input) = Left (MalformedCBOR "truncated CBOR")
            | otherwise = Right (BS.drop (fromInteger count) input)


scanCBORItems :: Int -> Integer -> ByteString -> Either CTAPError ByteString
scanCBORItems _ 0 bytes = Right bytes
scanCBORItems depth count bytes = case scanCBORItem (depth + 1) bytes of
    Left failure -> Left failure
    Right rest -> scanCBORItems depth (count - 1) rest


scanArgument :: Word8 -> ByteString -> Either CTAPError (Integer, ByteString)
scanArgument additionalInfo bytes
    | additionalInfo < 24 = Right (toInteger additionalInfo, bytes)
    | otherwise =
        let
            width = case additionalInfo of
                24 -> 1
                25 -> 2
                26 -> 4
                _ -> 8
        in
            if BS.length bytes < width
                then Left (MalformedCBOR "truncated CBOR")
                else
                    Right
                        ( BS.foldl'
                            (\acc byte -> (acc `shiftL` 8) .|. toInteger byte)
                            0
                            (BS.take width bytes)
                        , BS.drop width bytes
                        )


-- | Refuse a term in which any map, at any depth, repeats a key.
checkDuplicateKeys :: Term -> Either CTAPError ()
checkDuplicateKeys = \case
    TMap fields -> checkMap fields
    TMapI fields -> checkMap fields
    TList items -> traverse_ checkDuplicateKeys items
    TListI items -> traverse_ checkDuplicateKeys items
    TTagged _ item -> checkDuplicateKeys item
    _ -> Right ()
    where
        checkMap fields
            | hasDuplicate (map (normalizeKey . fst) fields) = Left DuplicateMapKey
            | otherwise =
                traverse_ (\(key, value) -> checkDuplicateKeys key >> checkDuplicateKeys value) fields
        hasDuplicate keys = or (zipWith (==) sorted (drop 1 sorted))
            where
                sorted = sort keys


{- | A map key with encoding differences erased: small and big integers
unify, as do definite and indefinite strings, so equal keys compare equal
however they were written.
-}
data NormalizedKey
    = NormalizedInt Integer
    | NormalizedBytes ByteString
    | NormalizedText Text
    | NormalizedList [NormalizedKey]
    | NormalizedMap [(NormalizedKey, NormalizedKey)]
    | NormalizedTag Word64 NormalizedKey
    | NormalizedOther String
    deriving stock (Eq, Ord)


normalizeKey :: Term -> NormalizedKey
normalizeKey = \case
    TInt value -> NormalizedInt (toInteger value)
    TInteger value -> NormalizedInt value
    TBytes bytes -> NormalizedBytes bytes
    TBytesI bytes -> NormalizedBytes (BL.toStrict bytes)
    TString text -> NormalizedText text
    TStringI text -> NormalizedText (TL.toStrict text)
    TList items -> NormalizedList (map normalizeKey items)
    TListI items -> NormalizedList (map normalizeKey items)
    TMap fields -> NormalizedMap (sort (map normalizePair fields))
    TMapI fields -> NormalizedMap (sort (map normalizePair fields))
    TTagged tag item -> NormalizedTag tag (normalizeKey item)
    other -> NormalizedOther (show other)
    where
        normalizePair (key, value) = (normalizeKey key, normalizeKey value)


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
