{-# LANGUAGE CPP #-}

-- | IPC の口（設計書 9.9.3, NFR-SEC-014）：接続した相手の確認・時間切れ・メッセージの読み書き。
module Owl.Infrastructure.Ipc.PipeSpec (spec) where

import Test.Hspec

import Owl.Infrastructure.Ipc.Pipe


#if defined(mingw32_HOST_OS)
import Control.Concurrent (threadDelay)
import Control.Exception (IOException, bracket, try)
import Data.Bits ((.|.))
import Data.Foldable (for_)
import Data.Word (Word8)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Array (peekArray, withArrayLen)
import Foreign.Ptr (castPtr)
import System.Win32.File
    ( closeHandle
    , createFile
    , fILE_ATTRIBUTE_NORMAL
    , gENERIC_READ
    , gENERIC_WRITE
    , oPEN_EXISTING
    , win32_ReadFile
    , win32_WriteFile
    )
import System.Win32.NamedPipes
    ( OpenMode
    , createNamedPipe
    , pIPE_ACCESS_INBOUND
    , pIPE_ACCESS_OUTBOUND
    , pIPE_TYPE_BYTE
    , pIPE_UNLIMITED_INSTANCES
    , pIPE_WAIT
    )
import System.Process (readProcess)
import System.Win32.Process (getCurrentProcessId)
import System.Win32.Types (HANDLE)

import Data.ByteString qualified as BS
import Data.UUID.Types qualified as UUID

import Owl.Infrastructure.IdGen (newIdSupply)


newName :: IO FilePath
newName = (\supply -> "\\\\.\\pipe\\owl-test-" <> UUID.toString (supply 0)) <$> newIdSupply


-- | 口を作り、終わったら閉じる。
withPipes :: (FilePath -> Pipes -> IO ()) -> IO ()
withPipes body = do
    name <- newName
    bracket (openPipes name) (either (const (pure ())) closePipes) \case
        Left e -> expectationFailure ("pipes: " <> show e)
        Right p -> body name p


-- | 現在の利用者の SID（@whoami /user@ の CSV の最後の欄）。
currentSid :: IO String
currentSid = do
    out <- readProcess "whoami" ["/user", "/fo", "csv", "/nh"] ""
    case reverse (splitOn (filter (`notElem` ['\r', '\n']) out)) of
        sid : _ | take 2 sid == "S-" -> pure sid
        _ -> fail ("unexpected whoami output: " <> out)
    where
        splitOn s = case break (== ',') s of
            (field, []) -> [unquote field]
            (field, _ : rest) -> unquote field : splitOn rest
        unquote = filter (/= '"')


-- | hushway の役：@-up@ に書き、@-down@ から読む。
withClient :: FilePath -> ((HANDLE, HANDLE) -> IO a) -> IO a
withClient name =
    bracket
        ( (,)
            <$> createFile (name <> "-up") gENERIC_WRITE 0 Nothing oPEN_EXISTING fILE_ATTRIBUTE_NORMAL Nothing
            <*> createFile (name <> "-down") gENERIC_READ 0 Nothing oPEN_EXISTING fILE_ATTRIBUTE_NORMAL Nothing
        )
        (\(up, down) -> closeHandle up >> closeHandle down)


-- | 同じ名前の口を、インスタンス数の上限なしで作ろうとする（別のプロセスの役）。
squat :: FilePath -> OpenMode -> IO HANDLE
squat name access = createNamedPipe name access (pIPE_TYPE_BYTE .|. pIPE_WAIT) pIPE_UNLIMITED_INSTANCES 512 512 0 Nothing


clientWrite :: HANDLE -> [Word8] -> IO ()
clientWrite h bytes = withArrayLen bytes \len ptr -> do
    n <- win32_WriteFile h (castPtr ptr) (fromIntegral len) Nothing
    n `shouldBe` fromIntegral len


clientRead :: HANDLE -> Int -> IO [Word8]
clientRead h len = allocaBytes len \ptr -> do
    n <- win32_ReadFile h ptr (fromIntegral len) Nothing
    peekArray (fromIntegral n) (castPtr ptr)


spec :: Spec
spec = describe "Pipe (Windows)" $ do
    it "NFR-SEC-014 accepts the process it was told to expect, and carries messages both ways" $
        withPipes \name p -> withClient name \(up, down) -> do
            me <- getCurrentProcessId
            acceptPipes p me (threadDelay 5000000) `shouldReturn` Right ()
            clientWrite up [0, 0, 0, 3, 7, 8, 9, 0, 0, 0, 0]
            readMessage p `shouldReturn` Right (Just (BS.pack [7, 8, 9]))
            readMessage p `shouldReturn` Right (Just BS.empty)
            writeMessage p (BS.pack [1, 2]) `shouldReturn` Right ()
            clientRead down 6 `shouldReturn` [0, 0, 0, 2, 1, 2]
    it "NFR-SEC-012 lets only the current user open either pipe" $
        withPipes \_ p -> do
            sid <- currentSid
            pipeAccess p `shouldReturn` Right (replicate 2 ("D:P(A;;FA;;;" <> sid <> ")"))
    it "NFR-SEC-014 refuses a client that is not the expected process" $
        withPipes \name p -> withClient name \_ -> do
            me <- getCurrentProcessId
            acceptPipes p (me + 1) (threadDelay 5000000) `shouldReturn` Left WrongClient
    it "NFR-SEC-014 gives up when told to, for example when nobody connects in time" $
        withPipes \_ p -> do
            me <- getCurrentProcessId
            acceptPipes p me (threadDelay 200000) `shouldReturn` Left AcceptGaveUp
    it "NFR-SEC-014 refuses a name someone else created first, so hushway cannot be led to them" $
        for_ [("-up", pIPE_ACCESS_INBOUND), ("-down", pIPE_ACCESS_OUTBOUND)] \(suffix, access) -> do
            name <- newName
            bracket (squat (name <> suffix) access) closeHandle \_ -> do
                ours <- openPipes name
                for_ (either (const Nothing) Just ours) closePipes
                -- FILE_FLAG_FIRST_PIPE_INSTANCE による拒否（ERROR_ACCESS_DENIED）
                (suffix, either Just (const Nothing) ours) `shouldBe` (suffix, Just (PipeFailed 5))
    it "NFR-SEC-014 leaves no room for a second instance of its own pipes" $
        withPipes \name _ ->
            for_ [("-up", pIPE_ACCESS_INBOUND), ("-down", pIPE_ACCESS_OUTBOUND)] \(suffix, access) -> do
                second <- try @IOException (squat (name <> suffix) access)
                for_ (either (const Nothing) Just second) closeHandle
                (suffix, either (const True) (const False) second) `shouldBe` (suffix, True)
    it "tells a close between messages from a close in the middle of one" $ do
        withPipes \name p -> do
            me <- getCurrentProcessId
            withClient name \_ -> acceptPipes p me (threadDelay 5000000) `shouldReturn` Right ()
            readMessage p `shouldReturn` Right Nothing
        withPipes \name p -> do
            me <- getCurrentProcessId
            withClient name \(up, _) -> do
                acceptPipes p me (threadDelay 5000000) `shouldReturn` Right ()
                clientWrite up [0, 0, 0, 5, 1, 2]
            readMessage p `shouldReturn` Left BrokenFrame
        withPipes \name p -> do
            me <- getCurrentProcessId
            withClient name \(up, _) -> do
                acceptPipes p me (threadDelay 5000000) `shouldReturn` Right ()
                clientWrite up [0, 0]
            readMessage p `shouldReturn` Left BrokenFrame
    it "NFR-SEC-014 refuses a length beyond the maximum without reading it" $
        withPipes \name p -> withClient name \(up, _) -> do
            me <- getCurrentProcessId
            acceptPipes p me (threadDelay 5000000) `shouldReturn` Right ()
            clientWrite up [0x01, 0x00, 0x00, 0x01]
            readMessage p `shouldReturn` Left BrokenFrame
#else
spec :: Spec
spec = describe "Pipe (not Windows)" $
    it "says the IPC is not available instead of using something weaker" $
        openPipes "/tmp/owl-test" >>= \r -> either (`shouldBe` PipeUnsupported) (const (expectationFailure "opened")) r
#endif
