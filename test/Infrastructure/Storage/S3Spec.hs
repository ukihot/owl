{- | S3 互換の Storage Provider（設計書 6.21.3・9.12.1、Phase 13 T13-02）。
実 S3 には接続せず、輸送を差し替えた疑似 S3 と署名の既知の値で確かめる。
-}
module Infrastructure.Storage.S3Spec (spec) where

import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Test.Hspec

import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Infrastructure.Storage.Local (StorageError (..))
import Infrastructure.Storage.S3

import Domain.Storage qualified as S


config :: S3Config
config = case mkS3Config "http://example.com" "us-east-1" "bucket" "owl/" of
    Right c -> c
    Left e -> error (T.unpack e)


credentials :: S3Credentials
credentials =
    S3Credentials "AKIDEXAMPLE" (BA.pack (BS.unpack "wJalrXUtnFEMI/K7MDENG+bPxRfiCYEXAMPLEKEY"))


at :: UTCTime
at = UTCTime (fromGregorian 2015 8 30) (12 * 3600 + 36 * 60)


-- | メモリ上の疑似 S3。要求を記録し、状態コードと本文を返す。
fakeS3 :: IO (S3Transport, IO [S3Request])
fakeS3 = do
    objects <- newIORef (Map.empty :: Map.Map T.Text BS.ByteString)
    seen <- newIORef []
    let
        transport = S3Transport \request -> do
            modifyIORef' seen (<> [request])
            store <- readIORef objects
            case (requestMethod request, take 1 (T.splitOn "?" (requestTarget request))) of
                ("PUT", [path]) -> do
                    modifyIORef' objects (Map.insert path (requestBody request))
                    pure (Right (S3Response 200 [] ""))
                ("GET", [path])
                    | "?versioning" `T.isInfixOf` requestTarget request ->
                        pure
                            ( Right
                                ( S3Response
                                    200
                                    []
                                    "<VersioningConfiguration><Status>Enabled</Status></VersioningConfiguration>"
                                )
                            )
                    | "?list-type=2" `T.isInfixOf` requestTarget request ->
                        pure
                            ( Right
                                ( S3Response
                                    200
                                    []
                                    ( TE.encodeUtf8
                                        ( "<ListBucketResult><Contents><Key>owl/a_b</Key><Size>3</Size></Contents>"
                                            <> "<Contents><Key>owl/c_d</Key><Size>5</Size></Contents></ListBucketResult>"
                                        )
                                    )
                                )
                            )
                    | Just body <- Map.lookup path store ->
                        pure (Right (S3Response 200 [] body))
                    | otherwise -> pure (Right (S3Response 404 [] "<Error><Code>NoSuchKey</Code></Error>"))
                ("HEAD", [path]) ->
                    pure
                        ( Right
                            ( if Map.member path store
                                then S3Response 200 [("content-length", "3")] ""
                                else S3Response 404 [] ""
                            )
                        )
                _ -> pure (Right (S3Response 400 [] ""))
    pure (transport, readIORef seen)


spec :: Spec
spec = describe "S3 Storage Provider 9.12" $ do
    it "ST1 identity contains endpoint, bucket and prefix but no credentials" $ do
        let
            identity = S.storageIdentityText (s3Identity config)
        identity `shouldNotSatisfy` T.isInfixOf "AKIDEXAMPLE"
        identity `shouldNotSatisfy` T.isInfixOf "wJalr"
        -- 同じ設定は同じ識別情報（ST6）、バケットが違えば違う
        s3Identity config `shouldBe` s3Identity config
        case mkS3Config "http://example.com" "us-east-1" "other" "owl/" of
            Right other -> s3Identity other `shouldNotBe` s3Identity config
            Left e -> expectationFailure (T.unpack e)
        S.providerType (s3Input config) `shouldBe` S.ObjectStorage
    it "refuses endpoints with userinfo, paths, queries or non-http schemes" $ do
        mapM_
            ( \endpoint ->
                mkS3Config endpoint "us-east-1" "bucket" "" `shouldSatisfy` either (const True) (const False)
            )
            [ "http://user:pass@example.com"
            , "http://example.com/path"
            , "http://example.com?x=1"
            , "ftp://example.com"
            , "example.com"
            , "http://"
            , "http://exa mple.com"
            ]
        mkS3Config "https://s3.example.com:8443" "auto" "bucket" ""
            `shouldSatisfy` either (const False) (const True)
        mkS3Config "http://example.com" "us-east-1" "Bad Bucket" ""
            `shouldSatisfy` either (const True) (const False)
        mkS3Config "http://example.com" "us-east-1" "bucket" "../escape"
            `shouldSatisfy` either (const True) (const False)
    it "signs requests with SigV4 (known value) and never puts the secret in headers" $ do
        let
            request =
                signRequest
                    config
                    credentials
                    at
                    (S3Request "GET" "/bucket/key" [] "")
            headers = Map.fromList (requestHeaders request)
        Map.lookup "x-amz-date" headers `shouldBe` Just "20150830T123600Z"
        Map.lookup "authorization" headers
            `shouldBe` Just
                ( "AWS4-HMAC-SHA256 Credential=AKIDEXAMPLE/20150830/us-east-1/s3/aws4_request, "
                    <> "SignedHeaders=host;x-amz-content-sha256;x-amz-date, "
                    <> "Signature=067b6e0c4eaa920f4848531dc97cb93774c566603be0292a387d83e32c616c27"
                )
        show credentials `shouldNotContain` "wJalr"
    it "puts, gets, heads and lists objects through the transport" $ do
        (transport, seen) <- fakeS3
        putObject transport config credentials at "a_b" "abc" `shouldReturn` Right ()
        getObject transport config credentials at "a_b" `shouldReturn` Right "abc"
        headObject transport config credentials at "a_b" `shouldReturn` Right 3
        getObject transport config credentials at "missing" `shouldReturn` Left ObjectMissing
        headObject transport config credentials at "missing" `shouldReturn` Left ObjectMissing
        listObjects transport config credentials at
            `shouldReturn` Right [("a_b", 3), ("c_d", 5)]
        requests <- seen
        -- 鍵は prefix の下に置き、署名付きで送る
        map requestTarget requests
            `shouldSatisfy` all
                (\target -> T.isPrefixOf "/bucket/owl/" target || T.isPrefixOf "/bucket?" target)
        mapM_
            ( \request ->
                Map.lookup "authorization" (Map.fromList (requestHeaders request))
                    `shouldSatisfy` maybe False (T.isInfixOf "AWS4-HMAC-SHA256")
            )
            requests
    it "maps provider failures to storage errors without leaking the body" $ do
        let
            failing status =
                S3Transport (\_ -> pure (Right (S3Response status [] "secret detail")))
        getObject (failing 403) config credentials at "a" `shouldReturn` Left PermissionDenied
        getObject (failing 404) config credentials at "a" `shouldReturn` Left ObjectMissing
        getObject (failing 500) config credentials at "a" `shouldReturn` Left ProviderFailure
        getObject (failing 507) config credentials at "a" `shouldReturn` Left StorageFull
        getObject (S3Transport (\_ -> pure (Left ProviderUnreachable))) config credentials at "a"
            `shouldReturn` Left ProviderUnreachable
    it "ST5 retention is unconfirmed unless the provider confirms versioning" $ do
        (transport, _) <- fakeS3
        checkRetention transport config credentials at
            `shouldReturn` Right [S.RetentionFeature S.Versioning (S.ConfirmedAt at)]
        let
            silent = S3Transport (\_ -> pure (Right (S3Response 200 [] "<VersioningConfiguration/>")))
        checkRetention silent config credentials at
            `shouldReturn` Right [S.RetentionFeature S.Versioning S.Unconfirmed]
        checkRetention
            (S3Transport (\_ -> pure (Right (S3Response 403 [] ""))))
            config
            credentials
            at
            `shouldReturn` Right [S.RetentionFeature S.Versioning S.Unconfirmed]
    it "credentials round-trip through the credential-store encoding" $ do
        case decodeCredentials (encodeCredentials credentials) of
            Just decoded -> do
                accessKeyId decoded `shouldBe` "AKIDEXAMPLE"
                BA.unpack (secretAccessKey decoded)
                    `shouldBe` BS.unpack "wJalrXUtnFEMI/K7MDENG+bPxRfiCYEXAMPLEKEY"
            Nothing -> expectationFailure "credentials did not round-trip"
        decodeCredentials "not json" `shouldBe` Nothing
        decodeCredentials "{\"accessKeyId\":\"\",\"secretAccessKey\":\"x\"}" `shouldBe` Nothing
    it "refuses object keys that escape the prefix" $ do
        (transport, _) <- fakeS3
        putObject transport config credentials at "../escape" "x"
            `shouldReturn` Left ProviderFailure
        getObject transport config credentials at "/absolute" `shouldReturn` Left ProviderFailure
        getObject transport config credentials at "a//b" `shouldReturn` Left ProviderFailure
    it "https endpoints are registered but the plain transport refuses them" $ do
        case mkS3Config "https://s3.example.com" "auto" "bucket" "" of
            Left e -> expectationFailure (T.unpack e)
            Right https ->
                (either Just (const Nothing) <$> httpTransport https) `shouldReturn` Just EndpointUnsupported
    it "parses http responses strictly (status, length, chunked)" $ do
        parseHttpResponse "HTTP/1.1 200 OK\r\nContent-Length: 3\r\n\r\nabc"
            `shouldBe` Right (S3Response 200 [("content-length", "3")] "abc")
        parseHttpResponse "HTTP/1.1 404 Not Found\r\nContent-Length: 0\r\n\r\n"
            `shouldBe` Right (S3Response 404 [("content-length", "0")] "")
        parseHttpResponse
            "HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n3\r\nabc\r\n0\r\n\r\n"
            `shouldBe` Right (S3Response 200 [("transfer-encoding", "chunked")] "abc")
        parseHttpResponse "garbage" `shouldSatisfy` either (const True) (const False)
        parseHttpResponse "HTTP/1.1 200 OK\r\nContent-Length: 9\r\n\r\nabc"
            `shouldSatisfy` either (const True) (const False)
        -- 巨大な本文は受け付けない
        parseHttpResponse
            (BC.pack "HTTP/1.1 200 OK\r\nContent-Length: 999999999\r\n\r\n")
            `shouldSatisfy` either (const True) (const False)
