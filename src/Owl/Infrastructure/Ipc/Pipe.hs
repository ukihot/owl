{-# LANGUAGE CPP #-}

{- | owl と hushway をつなぐ IPC の口（設計書 9.9.3）。

Windows では向きごとに 1 本、計 2 本の Named Pipe を owl が作る：@<名前>-up@（hushway → owl）と
@<名前>-down@（owl → hushway）。同期の入出力は 1 本の口では読み書きが互いを待つため、向きを分ける。

* アクセス制御：現在のユーザーの SID だけに許す DACL（@D:P(A;;GA;;;<SID>)@）。
* 先取りの防止：@FILE_FLAG_FIRST_PIPE_INSTANCE@ と最大 1 インスタンス。リモートからの接続は拒否する。
* 接続した相手の確認：@GetNamedPipeClientProcessId@ が起動した hushway の PID と一致しなければ拒否する。

Unix Domain Socket の口はまだない（'PipeUnsupported' を返し、黙って別の方式に切り替えない）。
-}
module Owl.Infrastructure.Ipc.Pipe
    ( Pipes
    , PipeError (..)
    , openPipes
    , acceptPipes
    , readMessage
    , writeMessage
    , closePipes
    , pipeAccess
    )
where

import Data.ByteString (ByteString)
import Data.Word (Word32)
import System.Process (Pid)


#if defined(mingw32_HOST_OS)
import Control.Concurrent (forkIO, killThread)
import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Exception (IOException, bracket, finally, mask_, try)
import Control.Monad (void)
import Data.Bits ((.|.))
import Data.IORef (newIORef, readIORef, writeIORef)
import Foreign.C.String (CWString, peekCWString, withCWString)
import Foreign.Marshal.Alloc (alloca, allocaBytes)
import Foreign.Ptr (Ptr, castPtr, nullPtr, plusPtr)
import Foreign.Storable (peek, pokeByteOff)
import System.Win32.File
    ( closeHandle
    , createFile
    , fILE_ATTRIBUTE_NORMAL
    , gENERIC_READ
    , gENERIC_WRITE
    , oPEN_EXISTING
    )
import System.Win32.NamedPipes
    ( pIPE_ACCESS_INBOUND
    , pIPE_ACCESS_OUTBOUND
    , pIPE_READMODE_BYTE
    , pIPE_REJECT_REMOTE_CLIENTS
    , pIPE_TYPE_BYTE
    , pIPE_WAIT
    )
import System.Win32.Process (getCurrentProcess)
import System.Win32.Types (BOOL, DWORD, HANDLE, getLastError, iNVALID_HANDLE_VALUE)

import Data.ByteString qualified as BS
import Data.ByteString.Internal qualified as BSI
import Data.ByteString.Unsafe qualified as BSU

import Owl.Infrastructure.Ipc.Message (frameLength, framed)
#endif


data PipeError
    = -- | この OS の IPC の口はまだない
      PipeUnsupported
    | -- | 口を作れない・読み書きできない（Win32 のエラーコード）
      PipeFailed Word32
    | -- | 起動した hushway でない相手が接続した
      WrongClient
    | -- | 接続を待つのを諦めた（時間切れ・子プロセスの終了）
      AcceptGaveUp
    | -- | メッセージの途中で閉じた、または長さが上限を超えた
      BrokenFrame
    deriving stock (Eq, Show)

#if defined(mingw32_HOST_OS)

data Pipes = Pipes
    { pipesName :: FilePath
    , pipesUp :: HANDLE
    , pipesDown :: HANDLE
    , pipesWrite :: MVar ()
    }


-- | 2 本の口を作る。@name@ は @\\.\pipe\…@ の形。
openPipes :: FilePath -> IO (Either PipeError Pipes)
openPipes name =
    withOwnerOnly \attributes ->
        create (name <> "-up") pIPE_ACCESS_INBOUND attributes >>= \case
            Left e -> pure (Left e)
            Right up ->
                create (name <> "-down") pIPE_ACCESS_OUTBOUND attributes >>= \case
                    Left e -> closeHandle up >> pure (Left e)
                    Right down -> Right . Pipes name up down <$> newMVar ()
    where
        create path access attributes = withCWString path \cpath -> do
            h <-
                c_CreateNamedPipeW
                    cpath
                    (access .|. fileFlagFirstPipeInstance)
                    (pIPE_TYPE_BYTE .|. pIPE_READMODE_BYTE .|. pIPE_WAIT .|. pIPE_REJECT_REMOTE_CLIENTS)
                    1
                    bufferSize
                    bufferSize
                    0
                    attributes
            if h == iNVALID_HANDLE_VALUE then Left . PipeFailed <$> getLastError else pure (Right h)


{- | hushway（PID @pid@）の接続を待つ。@giveUp@ が戻ったら諦める（時間切れ・子プロセスの終了など）。
相手の PID が違えば 'WrongClient'。諦めるときは自分で接続して待ちを解き、その接続も拒否する。
-}
acceptPipes :: Pipes -> Pid -> IO () -> IO (Either PipeError ())
acceptPipes p pid giveUp = do
    gaveUp <- newIORef False
    bracket (forkIO (giveUp >> writeIORef gaveUp True >> unblock)) killThread \_ -> do
        result <- acceptOne (pipesUp p) >>= either (pure . Left) (const (acceptOne (pipesDown p)))
        late <- readIORef gaveUp
        pure (if late then Left AcceptGaveUp else result)
    where
        acceptOne h = do
            connected <- c_ConnectNamedPipe h nullPtr
            code <- if connected then pure 0 else getLastError
            if connected || code == errorPipeConnected
                then do
                    client <- clientProcess h
                    pure case client of
                        Just c | c == pid -> Right ()
                        _ -> Left WrongClient
                else pure (Left (PipeFailed code))
        clientProcess h = alloca \out -> do
            ok <- c_GetNamedPipeClientProcessId h out
            if ok then Just <$> peek out else pure Nothing
        unblock = mapM_ touch [(pipesName p <> "-up", gENERIC_WRITE), (pipesName p <> "-down", gENERIC_READ)]
        touch (path, access) =
            void (try @IOException (createFile path access 0 Nothing oPEN_EXISTING fILE_ATTRIBUTE_NORMAL Nothing >>= closeHandle))


-- | 次のメッセージ。相手がメッセージの境目で閉じたら 'Nothing'。
readMessage :: Pipes -> IO (Either PipeError (Maybe ByteString))
readMessage p =
    readExact (pipesUp p) 4 >>= \case
        Left e -> pure (Left e)
        Right Nothing -> pure (Right Nothing)
        Right (Just header) -> case frameLength header of
            Nothing -> pure (Left BrokenFrame)
            Just 0 -> pure (Right (Just BS.empty))
            Just n ->
                readExact (pipesUp p) n >>= \case
                    Right (Just body) -> pure (Right (Just body))
                    Right Nothing -> pure (Left BrokenFrame)
                    Left e -> pure (Left e)


-- | メッセージを書く（複数のスレッドから呼んでも混ざらない）。
writeMessage :: Pipes -> ByteString -> IO (Either PipeError ())
writeMessage p body = case framed body of
    Nothing -> pure (Left BrokenFrame)
    Just frame -> withMVar (pipesWrite p) \_ -> writeAll frame
    where
        writeAll b
            | BS.null b = pure (Right ())
            | otherwise = do
                r <- BSU.unsafeUseAsCStringLen b \(ptr, len) -> alloca \written -> do
                    ok <- c_WriteFile (pipesDown p) (castPtr ptr) (fromIntegral len) written nullPtr
                    if ok then Right <$> peek written else Left <$> getLastError
                case r of
                    Left code -> pure (Left (PipeFailed code))
                    Right n -> writeAll (BS.drop (fromIntegral n) b)


-- | 2 本の口に実際に付いている DACL（SDDL の文字列）。アクセス制御の確認に使う。
pipeAccess :: Pipes -> IO (Either PipeError [String])
pipeAccess p = fmap sequence (mapM dacl [pipesUp p, pipesDown p])
    where
        dacl h = alloca \descriptorOut -> do
            code <-
                c_GetSecurityInfo h seKernelObject daclSecurityInformation nullPtr nullPtr nullPtr nullPtr descriptorOut
            if code /= 0
                then pure (Left (PipeFailed code))
                else do
                    descriptor <- peek descriptorOut
                    (`finally` c_LocalFree descriptor) $ alloca \textOut -> do
                        ok <- c_ConvertSecurityDescriptorToStringSecurityDescriptorW descriptor 1 daclSecurityInformation textOut nullPtr
                        if not ok
                            then Left . PipeFailed <$> getLastError
                            else do
                                text <- peek textOut
                                Right <$> peekCWString text `finally` c_LocalFree (castPtr text)


{- | 口を閉じる。読み込み中のスレッドがあれば、先に hushway を止めて読み込みを終わらせてから呼ぶ
（同期の入出力の途中で閉じると、閉じる側が待たされる）。
-}
closePipes :: Pipes -> IO ()
closePipes p = mask_ (closeHandle (pipesUp p) `finally` closeHandle (pipesDown p))


-- | @n@ バイトを読む。最初の 1 バイトの前に閉じたら @Right Nothing@、途中なら 'BrokenFrame'。
readExact :: HANDLE -> Int -> IO (Either PipeError (Maybe ByteString))
readExact h n = do
    (bytes, got) <- BSI.createUptoN' n \buf -> go buf 0
    pure case got of
        Left code
            | code == errorBrokenPipe && BS.null bytes -> Right Nothing
            | code == errorBrokenPipe -> Left BrokenFrame
            | otherwise -> Left (PipeFailed code)
        Right () -> Right (Just bytes)
    where
        go buf off
            | off >= n = pure (off, Right ())
            | otherwise = do
                r <- alloca \readCount -> do
                    ok <- c_ReadFile h (buf `plusPtr` off) (fromIntegral (n - off)) readCount nullPtr
                    if ok then Right <$> peek readCount else Left <$> getLastError
                case r of
                    Left code -> pure (off, Left code)
                    Right 0 -> pure (off, Left errorBrokenPipe)
                    Right k -> go buf (off + fromIntegral k)


-- | 現在のユーザーの SID だけにすべてのアクセスを許すセキュリティ属性で @action@ を行う。
withOwnerOnly :: (Ptr () -> IO (Either PipeError a)) -> IO (Either PipeError a)
withOwnerOnly action =
    currentUserSid >>= \case
        Left e -> pure (Left e)
        Right sid -> withCWString ("D:P(A;;GA;;;" <> sid <> ")") \sddl -> alloca \descriptorOut -> do
            ok <- c_ConvertStringSecurityDescriptorToSecurityDescriptorW sddl 1 descriptorOut nullPtr
            if not ok
                then Left . PipeFailed <$> getLastError
                else do
                    descriptor <- peek descriptorOut
                    (`finally` c_LocalFree descriptor) $ allocaBytes 24 \attributes -> do
                        -- SECURITY_ATTRIBUTES（x64）：nLength・lpSecurityDescriptor・bInheritHandle
                        pokeByteOff attributes 0 (24 :: Word32)
                        pokeByteOff attributes 8 descriptor
                        pokeByteOff attributes 16 (0 :: Word32)
                        action attributes


currentUserSid :: IO (Either PipeError String)
currentUserSid = do
    process <- getCurrentProcess
    alloca \tokenOut ->
        c_OpenProcessToken process tokenQuery tokenOut `orFail` do
            token <- peek tokenOut
            (`finally` closeHandle token) $ alloca \needed -> do
                _ <- c_GetTokenInformation token tokenUser nullPtr 0 needed
                size <- peek needed
                allocaBytes (fromIntegral size) \info ->
                    c_GetTokenInformation token tokenUser info size needed `orFail` do
                        -- TOKEN_USER の先頭は SID_AND_ATTRIBUTES の Sid（ポインタ）
                        sid <- peek (castPtr info)
                        alloca \textOut ->
                            c_ConvertSidToStringSidW sid textOut `orFail` do
                                text <- peek textOut
                                Right <$> peekCWString text `finally` c_LocalFree (castPtr text)
    where
        orFail call next = call >>= \ok -> if ok then next else Left . PipeFailed <$> getLastError


bufferSize :: DWORD
bufferSize = 64 * 1024


fileFlagFirstPipeInstance :: DWORD
fileFlagFirstPipeInstance = 0x00080000


tokenQuery :: DWORD
tokenQuery = 0x8


tokenUser :: DWORD
tokenUser = 1


-- | SE_KERNEL_OBJECT（Named Pipe を含む）と DACL_SECURITY_INFORMATION。
seKernelObject, daclSecurityInformation :: DWORD
seKernelObject = 6
daclSecurityInformation = 4


errorBrokenPipe, errorPipeConnected :: DWORD
errorBrokenPipe = 109
errorPipeConnected = 535


-- 待つ呼び出しは safe にする（他の Haskell のスレッドを止めない）
foreign import ccall unsafe "windows.h CreateNamedPipeW"
    c_CreateNamedPipeW :: CWString -> DWORD -> DWORD -> DWORD -> DWORD -> DWORD -> DWORD -> Ptr () -> IO HANDLE

foreign import ccall safe "windows.h ConnectNamedPipe"
    c_ConnectNamedPipe :: HANDLE -> Ptr () -> IO BOOL

foreign import ccall safe "windows.h ReadFile"
    c_ReadFile :: HANDLE -> Ptr () -> DWORD -> Ptr DWORD -> Ptr () -> IO BOOL

foreign import ccall safe "windows.h WriteFile"
    c_WriteFile :: HANDLE -> Ptr () -> DWORD -> Ptr DWORD -> Ptr () -> IO BOOL

foreign import ccall unsafe "windows.h GetNamedPipeClientProcessId"
    c_GetNamedPipeClientProcessId :: HANDLE -> Ptr DWORD -> IO BOOL

foreign import ccall unsafe "windows.h OpenProcessToken"
    c_OpenProcessToken :: HANDLE -> DWORD -> Ptr HANDLE -> IO BOOL

foreign import ccall unsafe "windows.h GetTokenInformation"
    c_GetTokenInformation :: HANDLE -> DWORD -> Ptr () -> DWORD -> Ptr DWORD -> IO BOOL

foreign import ccall unsafe "sddl.h ConvertSidToStringSidW"
    c_ConvertSidToStringSidW :: Ptr () -> Ptr CWString -> IO BOOL

foreign import ccall unsafe "sddl.h ConvertStringSecurityDescriptorToSecurityDescriptorW"
    c_ConvertStringSecurityDescriptorToSecurityDescriptorW :: CWString -> DWORD -> Ptr (Ptr ()) -> Ptr DWORD -> IO BOOL

foreign import ccall unsafe "aclapi.h GetSecurityInfo"
    c_GetSecurityInfo
        :: HANDLE -> DWORD -> DWORD -> Ptr () -> Ptr () -> Ptr () -> Ptr () -> Ptr (Ptr ()) -> IO DWORD

foreign import ccall unsafe "sddl.h ConvertSecurityDescriptorToStringSecurityDescriptorW"
    c_ConvertSecurityDescriptorToStringSecurityDescriptorW
        :: Ptr () -> DWORD -> DWORD -> Ptr CWString -> Ptr DWORD -> IO BOOL

foreign import ccall unsafe "windows.h LocalFree"
    c_LocalFree :: Ptr () -> IO (Ptr ())

#else

data Pipes = Pipes


openPipes :: FilePath -> IO (Either PipeError Pipes)
openPipes _ = pure (Left PipeUnsupported)


acceptPipes :: Pipes -> Pid -> IO () -> IO (Either PipeError ())
acceptPipes _ _ _ = pure (Left PipeUnsupported)


readMessage :: Pipes -> IO (Either PipeError (Maybe ByteString))
readMessage _ = pure (Left PipeUnsupported)


writeMessage :: Pipes -> ByteString -> IO (Either PipeError ())
writeMessage _ _ = pure (Left PipeUnsupported)


closePipes :: Pipes -> IO ()
closePipes _ = pure ()


pipeAccess :: Pipes -> IO (Either PipeError [String])
pipeAccess _ = pure (Left PipeUnsupported)

#endif
