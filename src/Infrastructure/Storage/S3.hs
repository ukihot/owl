{-# LANGUAGE CPP #-}

{- | S3 互換オブジェクトストレージの Storage Provider（設計書 6.21.3・9.12.1、Phase 13 T13-02）。

- 認証情報はここでは持たない。呼び出し側が OS の資格情報ストアから読み、
  'S3Credentials' として渡す（FR-STG-007）。識別情報・ログ・要求の見出しに秘密鍵を出さない。
- 署名は AWS Signature Version 4。輸送（'S3Transport'）を差し替えられるので、
  実 S3 なしに疑似 S3 で検証できる。
- 既定の輸送は HTTP/1.1。**https のエンドポイントは未対応として拒否する**
  （TLS の依存を足す判断はレビュー待ち。黙って平文に落とさない）。
  平文 HTTP では原本を暗号化して置くこと（9.12.2）が前提になる。
- 削除・移動は対応しない（capabilities に入れない。ST2）。
- 保持機能は確認できたものだけを 'S.ConfirmedAt' とし、他は未確認（ST5）。
-}
module Infrastructure.Storage.S3
    ( S3Config
    , mkS3Config
    , s3Endpoint
    , s3Region
    , s3Bucket
    , s3Prefix
    , s3Identity
    , s3Input
    , s3Capabilities
    , S3Credentials (..)
    , encodeCredentials
    , decodeCredentials
    , S3Request (..)
    , S3Response (..)
    , S3Transport (..)
    , signRequest
    , putObject
    , getObject
    , headObject
    , listObjects
    , checkRetention
    , httpTransport
    , parseHttpResponse
    , renderHttpRequest
    )
where

import Control.Exception (IOException, bracket, try)
import Data.Aeson (decodeStrict, encode, object, withObject, (.:), (.=))
import Data.Aeson.Types (parseMaybe)
import Data.ByteArray (ScrubbedBytes)
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import Data.ByteString (ByteString)
import Data.Char (isAlphaNum, isDigit, isLower)
import Data.List (sortOn)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import Data.Time.Format (defaultTimeLocale, formatTime)

import Crypto.Hash qualified as Hash
import Crypto.MAC.HMAC qualified as HMAC
import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as LBS
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE


#if !defined(mingw32_HOST_OS)
import Network.Socket
    ( AddrInfo (..)
    , SocketType (..)
    , close
    , connect
    , defaultHints
    , getAddrInfo
    , socket
    )
import Network.Socket.ByteString (recv, sendAll)
#endif

import Domain.Shared.Digest (ObjectHash, digestHex, frameFields, sha256Text)
import Infrastructure.Storage.Local (StorageError (..))

import Domain.Storage qualified as S


-- | S3 互換の接続先。認証情報を含めない（ST1）。
data S3Config = S3Config {
    s3Scheme :: Text
    , s3Host :: Text
    , s3Port :: Maybe Int
    , s3Region :: Text
    , s3Bucket :: Text
    , s3Prefix :: Text
    }
    deriving stock (Eq, Show)


s3Endpoint :: S3Config -> Text
s3Endpoint config =
    s3Scheme config
        <> "://"
        <> s3Host config
        <> maybe "" (\port -> ":" <> T.show port) (s3Port config)


{- | 接続先を読む。利用者情報・パス・クエリを含むエンドポイントは拒否する
（認証情報の混入と、保存先の取り違えを防ぐ）。
-}
mkS3Config :: Text -> Text -> Text -> Text -> Either Text S3Config
mkS3Config endpoint region bucket prefix = do
    (scheme, authority) <- case T.splitOn "://" endpoint of
        [scheme, authority]
            | scheme `elem` ["http", "https"]
            , not (T.null authority)
            , not (T.any (`elem` ("/@?# " :: String)) authority) ->
                Right (scheme, authority)
        _ -> Left "endpoint must be http(s)://host[:port]"
    (host, port) <- case T.splitOn ":" authority of
        [host] | validHost host -> Right (T.toLower host, Nothing)
        [host, portText]
            | validHost host
            , Just port <- readPort portText ->
                Right (T.toLower host, Just port)
        _ -> Left "endpoint host or port is invalid"
    if validRegion region then Right () else Left "region is invalid"
    if validBucket bucket then Right () else Left "bucket is invalid"
    normalized <- normalizePrefix prefix
    pure (S3Config scheme host port region bucket normalized)
    where
        validHost host =
            not (T.null host)
                && T.length host <= 253
                && T.all (\c -> isAlphaNum c || c `elem` ("-." :: String)) host
                && not (T.isPrefixOf "." host)
                && not (T.isSuffixOf "." host)
                && not (T.isInfixOf ".." host)
        readPort text
            | not (T.null text)
            , T.all isDigit text
            , let
                port = read (T.unpack text) :: Int
            , port >= 1 && port <= 65535 =
                Just port
            | otherwise = Nothing
        validRegion text =
            not (T.null text)
                && T.length text <= 64
                && T.all (\c -> isLower c || isDigit c || c == '-') text
        validBucket text =
            T.length text >= 3
                && T.length text <= 63
                && T.all (\c -> isLower c || isDigit c || c `elem` ("-." :: String)) text
                && maybe False (isAlphaNum . fst) (T.uncons text)
                && maybe False (isAlphaNum . snd) (T.unsnoc text)
                && not (T.isInfixOf ".." text)
        normalizePrefix text
            | T.null text = Right ""
            | T.isPrefixOf "/" text || T.isInfixOf ".." text || T.isInfixOf "//" text =
                Left "prefix is invalid"
            | T.isSuffixOf "/" text = Right text
            | otherwise = Right (text <> "/")


-- | 同じ保存先を同じものと判定する識別情報（ST6）。認証情報を含めない（ST1）。
s3Identity :: S3Config -> S.StorageIdentity
s3Identity config =
    case S.mkStorageIdentity token of
        Just identity -> identity
        Nothing -> error "s3 identity token is a hex digest"
    where
        token =
            digestHex
                ( sha256Text
                    ( frameFields
                        [ "owl/s3/1"
                        , s3Endpoint config
                        , s3Region config
                        , s3Bucket config
                        , s3Prefix config
                        ]
                    )
                    :: ObjectHash
                )


s3Capabilities :: Set.Set S.StorageOperation
s3Capabilities =
    Set.fromList
        [ S.ListObjects
        , S.ReadObject
        , S.WriteObject
        , S.VerifyObject
        , S.GetMetadata
        , S.CheckAvailability
        , S.CheckRetention
        , S.EnumerateCandidates
        ]


s3Input :: S3Config -> S.StorageInput
s3Input config =
    S.StorageInput
        S.ObjectStorage
        (s3Identity config)
        s3Capabilities
        [S.RetentionFeature S.Versioning S.Unconfirmed]


-- | 認証情報。秘密鍵は 'Show' でも出さない。
data S3Credentials = S3Credentials {
    accessKeyId :: Text
    , secretAccessKey :: ScrubbedBytes
    }
    deriving stock Eq


instance Show S3Credentials where
    show credentials = "S3Credentials " <> show (accessKeyId credentials) <> " <redacted>"


-- | OS の資格情報ストアへ置く形。平文の設定ファイルには書かない。
encodeCredentials :: S3Credentials -> ByteString
encodeCredentials credentials =
    LBS.toStrict
        ( encode
            ( object
                [ "accessKeyId" .= accessKeyId credentials
                , "secretAccessKey" .= TE.decodeUtf8 (BA.convert (secretAccessKey credentials))
                ]
            )
        )


decodeCredentials :: ByteString -> Maybe S3Credentials
decodeCredentials bytes = do
    value <- decodeStrict bytes
    (keyId, secret) <-
        parseMaybe
            ( withObject "credentials" \object' ->
                (,) <$> object' .: "accessKeyId" <*> object' .: "secretAccessKey"
            )
            value
    if T.null keyId || T.null secret || T.length keyId > 256 || T.length secret > 1024
        then Nothing
        else
            Just
                ( S3Credentials
                    keyId
                    (BA.convert (TE.encodeUtf8 secret) :: ScrubbedBytes)
                )


-- | 輸送へ渡す要求。見出しの名前は小文字。
data S3Request = S3Request {
    requestMethod :: Text
    , requestTarget :: Text
    -- ^ パスとクエリ（@\/bucket\/key@、@\/bucket?list-type=2&prefix=…@）
    , requestHeaders :: [(Text, Text)]
    , requestBody :: ByteString
    }
    deriving stock (Eq, Show)


data S3Response = S3Response {
    responseStatus :: Int
    , responseHeaders :: [(Text, Text)]
    , responseBody :: ByteString
    }
    deriving stock (Eq, Show)


-- | 輸送。実装が二つある（HTTP と、テストの疑似 S3）ので関数のレコードにする。
newtype S3Transport = S3Transport {
    sendRequest :: S3Request -> IO (Either StorageError S3Response)
    }


-- | SigV4 で署名する。秘密鍵そのものは見出しに入らない。
signRequest :: S3Config -> S3Credentials -> UTCTime -> S3Request -> S3Request
signRequest config credentials now request =
    request {
        requestHeaders =
            [ ("host", hostHeader config)
            , ("x-amz-content-sha256", payloadHash)
            , ("x-amz-date", amzDate)
            , ("authorization", authorization)
            ]
                <> [(name, value) | (name, value) <- requestHeaders request, name /= "host"]
        }
    where
        amzDate = T.pack (formatTime defaultTimeLocale "%Y%m%dT%H%M%SZ" now)
        dateStamp = T.take 8 amzDate
        payloadHash = hexDigest (requestBody request)
        (path, query) = case T.breakOn "?" (requestTarget request) of
            (path', rest) -> (path', T.drop 1 rest)
        canonicalRequest =
            T.intercalate
                "\n"
                [ requestMethod request
                , canonicalUri path
                , canonicalQuery query
                , "host:" <> hostHeader config
                , "x-amz-content-sha256:" <> payloadHash
                , "x-amz-date:" <> amzDate
                , ""
                , "host;x-amz-content-sha256;x-amz-date"
                , payloadHash
                ]
        scope = dateStamp <> "/" <> s3Region config <> "/s3/aws4_request"
        stringToSign =
            T.intercalate
                "\n"
                [ "AWS4-HMAC-SHA256"
                , amzDate
                , scope
                , hexDigest (TE.encodeUtf8 canonicalRequest)
                ]
        signingKey =
            foldl'
                hmac
                (BA.convert (TE.encodeUtf8 ("AWS4" <> secretText)) :: ByteString)
                [dateStamp, s3Region config, "s3", "aws4_request"]
        secretText = TE.decodeUtf8 (BA.convert (secretAccessKey credentials))
        signature = hexBytes (hmac signingKey stringToSign)
        authorization =
            "AWS4-HMAC-SHA256 Credential="
                <> accessKeyId credentials
                <> "/"
                <> scope
                <> ", SignedHeaders=host;x-amz-content-sha256;x-amz-date, Signature="
                <> signature
        hmac key message =
            BA.convert
                ( HMAC.hmac key (TE.encodeUtf8 message)
                    :: HMAC.HMAC Hash.SHA256
                )


hostHeader :: S3Config -> Text
hostHeader config = s3Host config <> maybe "" (\port -> ":" <> T.show port) (s3Port config)


hexDigest :: ByteString -> Text
hexDigest = hexBytes . BA.convert . Hash.hashWith Hash.SHA256


hexBytes :: ByteString -> Text
hexBytes = TE.decodeUtf8 . convertToBase Base16


canonicalUri :: Text -> Text
canonicalUri = T.intercalate "/" . map uriEncode . T.splitOn "/"


canonicalQuery :: Text -> Text
canonicalQuery query
    | T.null query = ""
    | otherwise =
        T.intercalate "&"
            . sortOn id
            . map pair
            $ T.splitOn "&" query
    where
        pair part = case T.breakOn "=" part of
            (name, rest) -> uriEncode name <> "=" <> uriEncode (T.drop 1 rest)


uriEncode :: Text -> Text
uriEncode =
    T.concatMap \c ->
        if unreserved c
            then T.singleton c
            else
                T.concat
                    ( map
                        (\byte -> "%" <> T.toUpper (hexBytes (BS.singleton byte)))
                        (BS.unpack (TE.encodeUtf8 (T.singleton c)))
                    )
    where
        unreserved c = isAlphaNum c || c `elem` ("-_.~" :: String)


-- 操作 -------------------------------------------------------------------------

validKey :: Text -> Bool
validKey key =
    not (T.null key)
        && T.length key <= 512
        && not (T.isPrefixOf "/" key)
        && not (T.isInfixOf ".." key)
        && not (T.isInfixOf "//" key)
        && T.all (\c -> isAlphaNum c || c `elem` ("-_.~/" :: String)) key


objectTarget :: S3Config -> Text -> Text
objectTarget config key = "/" <> s3Bucket config <> "/" <> s3Prefix config <> key


send
    :: S3Transport
    -> S3Config
    -> S3Credentials
    -> UTCTime
    -> S3Request
    -> IO (Either StorageError S3Response)
send transport config credentials now request =
    sendRequest transport (signRequest config credentials now request)


-- | 状態コードを保存先の失敗に写す。本文は表示にも記録にも使わない。
statusError :: Int -> Maybe StorageError
statusError status
    | status >= 200 && status < 300 = Nothing
    | status == 403 || status == 401 = Just PermissionDenied
    | status == 404 = Just ObjectMissing
    | status == 507 = Just StorageFull
    | otherwise = Just ProviderFailure


putObject
    :: S3Transport
    -> S3Config
    -> S3Credentials
    -> UTCTime
    -> Text
    -> ByteString
    -> IO (Either StorageError ())
putObject transport config credentials now key body
    | not (validKey key) = pure (Left ProviderFailure)
    | otherwise = do
        response <-
            send transport config credentials now (S3Request "PUT" (objectTarget config key) [] body)
        pure (response >>= maybe (Right ()) Left . statusError . responseStatus)


getObject
    :: S3Transport
    -> S3Config
    -> S3Credentials
    -> UTCTime
    -> Text
    -> IO (Either StorageError ByteString)
getObject transport config credentials now key
    | not (validKey key) = pure (Left ProviderFailure)
    | otherwise = do
        response <-
            send transport config credentials now (S3Request "GET" (objectTarget config key) [] "")
        pure
            ( response >>= \r ->
                maybe (Right (responseBody r)) Left (statusError (responseStatus r))
            )


-- | 存在と大きさ。大きさが読めなければ失敗として扱う（0 と取り違えない）。
headObject
    :: S3Transport
    -> S3Config
    -> S3Credentials
    -> UTCTime
    -> Text
    -> IO (Either StorageError Integer)
headObject transport config credentials now key
    | not (validKey key) = pure (Left ProviderFailure)
    | otherwise = do
        response <-
            send transport config credentials now (S3Request "HEAD" (objectTarget config key) [] "")
        pure
            ( response >>= \r ->
                case statusError (responseStatus r) of
                    Just problem -> Left problem
                    Nothing ->
                        case lookup "content-length" (responseHeaders r) >>= readInteger of
                            Just size -> Right size
                            Nothing -> Left ProviderFailure
            )
    where
        readInteger text
            | not (T.null text) && T.all isDigit text = Just (read (T.unpack text))
            | otherwise = Nothing


-- | prefix の下のオブジェクト（キーと大きさ）。続きがあれば辿る（上限付き）。
listObjects
    :: S3Transport
    -> S3Config
    -> S3Credentials
    -> UTCTime
    -> IO (Either StorageError [(Text, Integer)])
listObjects transport config credentials now = go Nothing (0 :: Int) []
    where
        go token pages gathered
            | pages >= 100 = pure (Left ProviderFailure)
            | otherwise = do
                let
                    query =
                        "list-type=2&prefix="
                            <> uriEncode (s3Prefix config)
                            <> maybe "" (\t -> "&continuation-token=" <> uriEncode t) token
                    target = "/" <> s3Bucket config <> "?" <> query
                response <-
                    send transport config credentials now (S3Request "GET" target [] "")
                case response >>= \r ->
                    maybe (Right (responseBody r)) Left (statusError (responseStatus r)) of
                    Left problem -> pure (Left problem)
                    Right body -> do
                        let
                            entries =
                                [ (key, size)
                                | (fullKey, size) <- parseList body
                                , Just key <- [T.stripPrefix (s3Prefix config) fullKey]
                                , not (T.null key)
                                ]
                            next =
                                if "<IsTruncated>true</IsTruncated>" `BS.isInfixOf` body
                                    then xmlText "NextContinuationToken" body
                                    else Nothing
                        case next of
                            Just token' -> go (Just token') (pages + 1) (gathered <> entries)
                            Nothing -> pure (Right (gathered <> entries))


parseList :: ByteString -> [(Text, Integer)]
parseList body =
    [ (key, size)
    | chunk <- drop 1 (T.splitOn "<Contents>" (TE.decodeUtf8Lenient body))
    , Just key <- [xmlTextIn "Key" chunk]
    , Just sizeText <- [xmlTextIn "Size" chunk]
    , not (T.null sizeText)
    , T.all isDigit sizeText
    , let
        size = read (T.unpack sizeText)
    ]


xmlText :: Text -> ByteString -> Maybe Text
xmlText name body = xmlTextIn name (TE.decodeUtf8Lenient body)


xmlTextIn :: Text -> Text -> Maybe Text
xmlTextIn name text = case T.splitOn ("<" <> name <> ">") text of
    _ : rest : _ -> case T.splitOn ("</" <> name <> ">") rest of
        value : _ -> Just (unescapeXml value)
        [] -> Nothing
    _ -> Nothing


unescapeXml :: Text -> Text
unescapeXml =
    T.replace "&lt;" "<"
        . T.replace "&gt;" ">"
        . T.replace "&quot;" "\""
        . T.replace "&apos;" "'"
        . T.replace "&amp;" "&"


{- | 保持機能の確認（ST5）。バージョニングが有効と確認できたときだけ確認済みとし、
読めない・権限がない場合は未確認として返す（適合とは判定しない）。
-}
checkRetention
    :: S3Transport
    -> S3Config
    -> S3Credentials
    -> UTCTime
    -> IO (Either StorageError [S.RetentionFeature])
checkRetention transport config credentials now = do
    response <-
        send
            transport
            config
            credentials
            now
            (S3Request "GET" ("/" <> s3Bucket config <> "?versioning=") [] "")
    pure
        ( Right
            [ S.RetentionFeature
                S.Versioning
                ( case response of
                    Right r
                        | responseStatus r >= 200
                        , responseStatus r < 300
                        , "<Status>Enabled</Status>" `BS.isInfixOf` responseBody r ->
                            S.ConfirmedAt now
                    _ -> S.Unconfirmed
                )
            ]
        )


-- HTTP 輸送 --------------------------------------------------------------------

-- | 応答本文の上限。原本は全体をメモリに読む既存の形に合わせる。
maxResponseBytes :: Int
maxResponseBytes = 512 * 1024 * 1024


renderHttpRequest :: S3Request -> ByteString
renderHttpRequest request =
    TE.encodeUtf8
        ( T.intercalate
            "\r\n"
            ( [ requestMethod request <> " " <> requestTarget request <> " HTTP/1.1"
              ]
                <> [name <> ": " <> value | (name, value) <- requestHeaders request]
                <> [ "content-length: " <> T.show (BS.length (requestBody request))
                   , "connection: close"
                   , ""
                   , ""
                   ]
            )
        )
        <> requestBody request


-- | HTTP 応答を読む。長さが合わない・大きすぎる応答は拒否する。
parseHttpResponse :: ByteString -> Either StorageError S3Response
parseHttpResponse bytes = do
    (head', body) <- case BS.breakSubstring "\r\n\r\n" bytes of
        (h, rest)
            | BS.null rest -> Left ProviderFailure
            | otherwise -> Right (h, BS.drop 4 rest)
    lines' <- case BC.lines head' of
        [] -> Left ProviderFailure
        ls -> Right (map (BC.dropWhileEnd (== '\r')) ls)
    status <- case lines' of
        first : _
            | ["HTTP/1.1", code, _] <- take 3 (BC.words first)
            , Just (n, rest) <- BC.readInt code
            , BS.null rest ->
                Right n
            | ["HTTP/1.0", code, _] <- take 3 (BC.words first)
            , Just (n, rest) <- BC.readInt code
            , BS.null rest ->
                Right n
        _ -> Left ProviderFailure
    headers <- traverse headerLine (drop 1 lines')
    content <- case lookup "transfer-encoding" headers of
        Just encoding
            | "chunked" `T.isInfixOf` T.toLower encoding -> decodeChunked body
        _ -> case lookup "content-length" headers of
            Just lengthText
                | Just (n, rest) <- BC.readInt (TE.encodeUtf8 lengthText)
                , BS.null rest
                , n >= 0
                , n <= maxResponseBytes
                , BS.length body >= n ->
                    Right (BS.take n body)
            Just _ -> Left ProviderFailure
            Nothing
                | BS.length body <= maxResponseBytes -> Right body
                | otherwise -> Left ProviderFailure
    pure (S3Response status headers content)
    where
        headerLine line = case BC.break (== ':') line of
            (name, rest)
                | not (BS.null name)
                , Just (':', value) <- BC.uncons rest ->
                    Right
                        ( T.toLower (TE.decodeUtf8Lenient (BC.strip name))
                        , TE.decodeUtf8Lenient (BC.strip value)
                        )
            _ -> Left ProviderFailure


decodeChunked :: ByteString -> Either StorageError ByteString
decodeChunked = go []
    where
        go chunks rest = case BC.breakSubstring "\r\n" rest of
            (sizeLine, after)
                | BS.null after -> Left ProviderFailure
                | otherwise -> do
                    size <- readHex (BC.takeWhile (/= ';') sizeLine)
                    let
                        body = BS.drop 2 after
                    if size == 0
                        then Right (BS.concat (reverse chunks))
                        else
                            if BS.length body < size + 2
                                || BS.take 2 (BS.drop size body) /= "\r\n"
                                || sum (map BS.length chunks) + size > maxResponseBytes
                                then Left ProviderFailure
                                else go (BS.take size body : chunks) (BS.drop (size + 2) body)
        readHex text
            | BS.null text = Left ProviderFailure
            | otherwise =
                BC.foldl'
                    ( \acc c -> do
                        value <- acc
                        digit <- hexDigit c
                        let
                            next = value * 16 + digit
                        if next > maxResponseBytes then Left ProviderFailure else Right next
                    )
                    (Right 0)
                    text
        hexDigit c
            | isDigit c = Right (fromEnum c - fromEnum '0')
            | c >= 'a' && c <= 'f' = Right (fromEnum c - fromEnum 'a' + 10)
            | c >= 'A' && c <= 'F' = Right (fromEnum c - fromEnum 'A' + 10)
            | otherwise = Left ProviderFailure


{- | HTTP の輸送。https は未対応として拒否する（平文へ落とさない）。
Windows では @network@ を使わないため未対応とする。
-}
httpTransport :: S3Config -> IO (Either StorageError S3Transport)
#if defined(mingw32_HOST_OS)
httpTransport _config = pure (Left EndpointUnsupported)
#else
httpTransport config
    | s3Scheme config /= "http" = pure (Left EndpointUnsupported)
    | otherwise = pure (Right (S3Transport (sendHttp config)))


sendHttp :: S3Config -> S3Request -> IO (Either StorageError S3Response)
sendHttp config request = do
    resolved <-
        try @IOException
            ( getAddrInfo
                (Just defaultHints {addrSocketType = Stream})
                (Just (T.unpack (s3Host config)))
                (Just (show (fromMaybe 80 (s3Port config))))
            )
    case resolved of
        Left _ -> pure (Left ProviderUnreachable)
        Right [] -> pure (Left ProviderUnreachable)
        Right (address : _) -> do
            outcome <-
                try @IOException $
                    bracket (socket (addrFamily address) Stream (addrProtocol address)) close \sock -> do
                        connect sock (addrAddress address)
                        sendAll sock (renderHttpRequest request)
                        readAll sock []
            pure case outcome of
                Left _ -> Left ProviderUnreachable
                Right bytes -> parseHttpResponse bytes
    where
        readAll sock chunks = do
            chunk <- recv sock 65536
            if BS.null chunk
                then pure (BS.concat (reverse chunks))
                else
                    if sum (map BS.length chunks) + BS.length chunk > maxResponseBytes + 65536
                        then pure (BS.concat (reverse (chunk : chunks)))
                        else readAll sock (chunk : chunks)
#endif
