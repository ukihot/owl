module Test.CBORReference
    ( CBORValue (..)
    , decodeCBOR
    )
where

import Control.Monad (replicateM, when)
import Data.Binary.Get
    ( Get
    , getByteString
    , getWord16be
    , getWord32be
    , getWord64be
    , getWord8
    , runGetOrFail
    )
import Data.Bits (shiftR, (.&.))
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Word (Word64, Word8)

import Data.ByteString.Lazy qualified as BL
import Data.Text.Encoding qualified as TE


data CBORValue
    = CBORUInt Word64
    | CBORBytes ByteString
    | CBORText Text
    | CBORArray [CBORValue]
    | CBORMap [(CBORValue, CBORValue)]
    deriving stock (Eq, Show)


decodeCBOR :: ByteString -> Either String CBORValue
decodeCBOR bytes =
    case runGetOrFail (getValue 0) (BL.fromStrict bytes) of
        Left (_, _, message) -> Left message
        Right (remaining, _, value)
            | BL.null remaining -> Right value
            | otherwise -> Left "trailing CBOR bytes"


getValue :: Int -> Get CBORValue
getValue depth = do
    when (depth > 4) (fail "CBOR nesting exceeds CTAP limit")
    initial <- getWord8
    let
        majorType = initial `shiftR` 5
        additional = initial .&. 0x1f
    argument <- getArgument additional
    case majorType of
        0 -> pure (CBORUInt argument)
        2 -> CBORBytes <$> getSizedBytes argument
        3 -> do
            textBytes <- getSizedBytes argument
            case TE.decodeUtf8' textBytes of
                Left _ -> fail "invalid CBOR UTF-8 text"
                Right text -> pure (CBORText text)
        4 -> do
            arrayLength <- checkedLength argument
            CBORArray <$> replicateM arrayLength (getValue (depth + 1))
        5 -> do
            mapLength <- checkedLength argument
            CBORMap
                <$> replicateM mapLength ((,) <$> getValue (depth + 1) <*> getValue (depth + 1))
        _ -> fail "unsupported CBOR major type"


getArgument :: Word8 -> Get Word64
getArgument additional
    | additional < 24 = pure (fromIntegral additional)
    | additional == 24 = fromIntegral <$> getWord8
    | additional == 25 = fromIntegral <$> getWord16be
    | additional == 26 = fromIntegral <$> getWord32be
    | additional == 27 = getWord64be
    | otherwise = fail "indefinite or reserved CBOR argument"


getSizedBytes :: Word64 -> Get ByteString
getSizedBytes lengthInBytes = checkedLength lengthInBytes >>= getByteString


checkedLength :: Word64 -> Get Int
checkedLength lengthInBytes
    | lengthInBytes > 1024 = fail "CBOR test input exceeds its limit"
    | otherwise = pure (fromIntegral lengthInBytes)
