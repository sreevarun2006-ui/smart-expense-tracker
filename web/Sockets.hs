{-# LANGUAGE CPP #-}
-- |
-- Module      : Sockets
-- Description : A minimal TCP server socket, with no extra packages.
--
-- The usual Haskell socket library ('network') must be compiled with a
-- C toolchain, which some locked-down Windows machines block. This
-- module instead calls the operating system's own socket functions
-- directly, through Haskell's FOREIGN FUNCTION INTERFACE (FFI):
--
--   * Windows: ws2_32.dll (Winsock), part of every Windows install;
--   * Linux / macOS: the C library.
--
-- It offers only what the web server needs: listen on 127.0.0.1, accept
-- a connection, receive bytes, send bytes, close.
--
-- On Windows, start the server with  -lws2_32  so GHCi loads Winsock:
--     runghc -lws2_32 -isrc -iweb web\WebServer.hs
module Sockets
  ( Socket
  , withSockets
  , listenLocal
  , acceptConn
  , recvBytes
  , sendAllBytes
  , closeSocket
  ) where

import Control.Exception (throwIO)
import Control.Monad     (when)
import qualified Data.ByteString        as B
import qualified Data.ByteString.Unsafe as BU
import Data.Word         (Word8, Word16)
import Foreign.C.Types
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr       (Ptr, nullPtr, plusPtr, castPtr)
import Foreign.Storable  (pokeByteOff)
#if !defined(mingw32_HOST_OS)
import System.Posix.Types (CSsize (..))
#endif

#if defined(mingw32_HOST_OS)
# if defined(i386_HOST_ARCH)
#  define CALLCONV stdcall
# else
#  define CALLCONV ccall
# endif
#else
# define CALLCONV ccall
#endif

------------------------------------------------------------------------
-- Platform types and foreign imports
------------------------------------------------------------------------

#if defined(mingw32_HOST_OS)

-- | Winsock's SOCKET is an unsigned pointer-sized integer.
type RawSocket = CUIntPtr

invalidSocket :: RawSocket
invalidSocket = maxBound

foreign import CALLCONV safe "WSAStartup"
  c_WSAStartup :: CUShort -> Ptr () -> IO CInt
foreign import CALLCONV safe "socket"
  c_socket :: CInt -> CInt -> CInt -> IO RawSocket
foreign import CALLCONV safe "bind"
  c_bind :: RawSocket -> Ptr () -> CInt -> IO CInt
foreign import CALLCONV safe "listen"
  c_listen :: RawSocket -> CInt -> IO CInt
foreign import CALLCONV safe "accept"
  c_accept :: RawSocket -> Ptr () -> Ptr CInt -> IO RawSocket
foreign import CALLCONV safe "recv"
  c_recv :: RawSocket -> Ptr CChar -> CInt -> CInt -> IO CInt
foreign import CALLCONV safe "send"
  c_send :: RawSocket -> Ptr CChar -> CInt -> CInt -> IO CInt
foreign import CALLCONV safe "closesocket"
  c_close :: RawSocket -> IO CInt

-- | Winsock must be started once before any socket call (version 2.2).
withSockets :: IO a -> IO a
withSockets action = do
  r <- allocaBytes 1024 (c_WSAStartup 0x0202)
  when (r /= 0) (throwIO (userError ("Windows sockets could not start (code " ++ show r ++ ")")))
  action

recvRaw :: RawSocket -> Ptr CChar -> Int -> IO Int
recvRaw s buf n = fromIntegral <$> c_recv s buf (fromIntegral n) 0

sendRaw :: RawSocket -> Ptr CChar -> Int -> IO Int
sendRaw s buf n = fromIntegral <$> c_send s buf (fromIntegral n) 0

-- Not needed on Windows (and there it would let other programs share the port).
allowReuse :: RawSocket -> IO ()
allowReuse _ = pure ()

#else

type RawSocket = CInt

invalidSocket :: RawSocket
invalidSocket = -1

foreign import CALLCONV safe "socket"
  c_socket :: CInt -> CInt -> CInt -> IO RawSocket
foreign import CALLCONV safe "bind"
  c_bind :: RawSocket -> Ptr () -> CInt -> IO CInt
foreign import CALLCONV safe "listen"
  c_listen :: RawSocket -> CInt -> IO CInt
foreign import CALLCONV safe "accept"
  c_accept :: RawSocket -> Ptr () -> Ptr CInt -> IO RawSocket
foreign import CALLCONV safe "recv"
  c_recv :: RawSocket -> Ptr CChar -> CSize -> CInt -> IO CSsize
foreign import CALLCONV safe "send"
  c_send :: RawSocket -> Ptr CChar -> CSize -> CInt -> IO CSsize
foreign import CALLCONV safe "close"
  c_close :: RawSocket -> IO CInt
foreign import CALLCONV safe "setsockopt"
  c_setsockopt :: RawSocket -> CInt -> CInt -> Ptr () -> CInt -> IO CInt

withSockets :: IO a -> IO a
withSockets = id

recvRaw :: RawSocket -> Ptr CChar -> Int -> IO Int
recvRaw s buf n = fromIntegral <$> c_recv s buf (fromIntegral n) 0

-- MSG_NOSIGNAL (0x4000 on Linux) stops a closed browser tab from killing
-- the server with SIGPIPE.
sendRaw :: RawSocket -> Ptr CChar -> Int -> IO Int
sendRaw s buf n = fromIntegral <$> c_send s buf (fromIntegral n) msgNoSignal
  where
#if defined(linux_HOST_OS)
    msgNoSignal = 0x4000
#else
    msgNoSignal = 0
#endif

-- | SO_REUSEADDR, so the server can restart at once on the same port.
allowReuse :: RawSocket -> IO ()
allowReuse s = allocaBytes 4 $ \p -> do
  pokeByteOff p 0 (1 :: CInt)
  _ <- c_setsockopt s solSocket soReuseAddr p 4
  pure ()
  where
#if defined(linux_HOST_OS)
    solSocket = 1
    soReuseAddr = 2
#else
    solSocket = 0xffff
    soReuseAddr = 4
#endif

#endif

------------------------------------------------------------------------
-- The small API used by the server
------------------------------------------------------------------------

newtype Socket = Socket RawSocket

-- | Open a listening socket on 127.0.0.1 (this computer only).
listenLocal :: Int -> IO Socket
listenLocal port = do
  s <- c_socket 2 1 6                         -- AF_INET, SOCK_STREAM, TCP
  when (s == invalidSocket) (throwIO (userError "Could not create a socket."))
  allowReuse s
  -- struct sockaddr_in (16 bytes): family, port (big-endian), address, zero padding
  r <- allocaBytes 16 $ \addr -> do
    mapM_ (\i -> pokeByteOff addr i (0 :: Word8)) [0 .. 15]
    pokeByteOff addr 0 (2 :: Word16)                                   -- AF_INET
    pokeByteOff addr 2 (fromIntegral (port `div` 256) :: Word8)        -- port, high byte
    pokeByteOff addr 3 (fromIntegral (port `mod` 256) :: Word8)        -- port, low byte
    mapM_ (\(i, b) -> pokeByteOff addr i (b :: Word8)) (zip [4 ..] [127, 0, 0, 1])
    c_bind s addr 16
  when (r /= 0) $ do
    _ <- c_close s
    throwIO (userError ("Port " ++ show port ++ " is already in use. Close the other copy, "
                        ++ "or start with another port, for example: ... WebServer.hs 9000"))
  l <- c_listen s 16
  when (l /= 0) (throwIO (userError "Could not listen on the socket."))
  pure (Socket s)

-- | Wait for the next browser connection.
acceptConn :: Socket -> IO Socket
acceptConn (Socket s) = do
  c <- c_accept s nullPtr nullPtr
  when (c == invalidSocket) (throwIO (userError "accept failed"))
  pure (Socket c)

-- | Receive up to n bytes; an empty result means the connection closed.
recvBytes :: Socket -> Int -> IO B.ByteString
recvBytes (Socket s) n = allocaBytes n $ \buf -> do
  got <- recvRaw s buf n
  if got <= 0 then pure B.empty else B.packCStringLen (buf, got)

-- | Send every byte. RECURSION: keep sending what is left.
sendAllBytes :: Socket -> B.ByteString -> IO ()
sendAllBytes (Socket s) bytes = BU.unsafeUseAsCStringLen bytes (uncurry go)
  where
    go _ 0 = pure ()
    go p left = do
      sent <- sendRaw s p left
      if sent <= 0
        then pure ()                       -- the browser went away; give up quietly
        else go (castPtr (plusPtr p sent)) (left - sent)

closeSocket :: Socket -> IO ()
closeSocket (Socket s) = () <$ c_close s
