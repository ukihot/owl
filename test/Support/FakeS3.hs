{-# LANGUAGE CPP #-}

{- | メモリ上の疑似 S3 サーバー（PUT/GET だけ。署名は確かめない）。
実 S3・実ネットワークは使わない。Windows では S3 輸送自体が未対応のため使えない。
-}
module Support.FakeS3 (fakeS3Supported, withFakeS3) where

import Data.IORef (IORef)

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map


#if !defined(mingw32_HOST_OS)
import Control.Concurrent (forkIO, killThread)
import Control.Exception (bracket)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Network.Socket
    ( AddrInfo (..)
    , SocketType (..)
    , accept
    , bind
    , close
    , defaultHints
    , getAddrInfo
    , listen
    , socket
    , socketPort
    )
import Network.Socket.ByteString (recv, sendAll)

import Data.ByteString.Char8 qualified as BC
#endif


fakeS3Supported :: Bool
#if defined(mingw32_HOST_OS)
fakeS3Supported = False
#else
fakeS3Supported = True
#endif

#if defined(mingw32_HOST_OS)
withFakeS3 :: (Int -> IORef (Map.Map BS.ByteString BS.ByteString) -> IO ()) -> IO ()
withFakeS3 _ = pure ()
#else
withFakeS3 :: (Int -> IORef (Map.Map BS.ByteString BS.ByteString) -> IO ()) -> IO ()
withFakeS3 run = do
    objects <- newIORef Map.empty
    addresses <-
        getAddrInfo
            (Just defaultHints {addrSocketType = Stream})
            (Just "127.0.0.1")
            (Just "0")
    case addresses of
        [] -> fail "no address"
        address : _ ->
            bracket (socket (addrFamily address) Stream (addrProtocol address)) close \sock -> do
                bind sock (addrAddress address)
                listen sock 5
                port <- fromIntegral <$> socketPort sock
                thread <- forkIO (serve sock objects)
                run port objects
                killThread thread
    where
        serve sock objects = do
            (conn, _) <- accept sock
            request <- readRequest conn BS.empty
            respond conn objects request
            close conn
            serve sock objects
        readRequest conn gathered = do
            chunk <- recv conn 65536
            let
                whole = gathered <> chunk
            if BS.null chunk || complete whole
                then pure whole
                else readRequest conn whole
        complete bytes = case BS.breakSubstring "\r\n\r\n" bytes of
            (head', rest)
                | BS.null rest -> False
                | otherwise ->
                    let
                        body = BS.drop 4 rest
                        lengths =
                            [ n
                            | line <- BC.lines head'
                            , Just value <- [BC.stripPrefix "content-length: " (BC.map lower line)]
                            , Just (n, _) <- [BC.readInt value]
                            ]
                    in
                        case lengths of
                            n : _ -> BS.length body >= n
                            [] -> True
        lower c
            | c >= 'A' && c <= 'Z' = toEnum (fromEnum c + 32)
            | otherwise = c
        respond conn objects request = do
            let
                (head', rest) = BS.breakSubstring "\r\n\r\n" request
                body = BS.drop 4 rest
                target = case BC.words (headLine head') of
                    _ : path : _ -> path
                    _ -> ""
                method = case BC.words (headLine head') of
                    m : _ -> m
                    _ -> ""
            case method of
                "PUT" -> do
                    modifyIORef' objects (Map.insert target body)
                    sendAll conn "HTTP/1.1 200 OK\r\nContent-Length: 0\r\n\r\n"
                "GET" -> do
                    store <- readIORef objects
                    case Map.lookup target store of
                        Just found ->
                            sendAll
                                conn
                                ( "HTTP/1.1 200 OK\r\nContent-Length: "
                                    <> BC.pack (show (BS.length found))
                                    <> "\r\n\r\n"
                                    <> found
                                )
                        Nothing ->
                            sendAll conn "HTTP/1.1 404 Not Found\r\nContent-Length: 0\r\n\r\n"
                _ -> sendAll conn "HTTP/1.1 400 Bad Request\r\nContent-Length: 0\r\n\r\n"
        headLine bytes = case BC.lines bytes of
            line : _ -> line
            [] -> ""
#endif
