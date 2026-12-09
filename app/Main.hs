{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-unused-top-binds #-}

module Main (main) where

import Control.Concurrent (forkFinally)
import Control.Monad (forever)
import Network.Simple.TCP (HostPreference (HostAny), closeSock, recv, send, serve)
import Network.Socket
  ( Family (AF_INET),
    PortNumber,
    SockAddr (..),
    Socket,
    SocketOption (ReuseAddr),
    SocketType (Stream),
    accept,
    bind,
    close,
    defaultProtocol,
    listen,
    setSocketOption,
    socket,
    tupleToHostAddress,
    withSocketsDo,
  )
import System.IO (BufferMode (NoBuffering), hPutStrLn, hSetBuffering, stderr, stdout)

main :: IO ()
main = do
  -- Disable output buffering
  hSetBuffering stdout NoBuffering
  hSetBuffering stderr NoBuffering

  -- You can use print statements as follows for debugging, they'll be visible when running tests.
  hPutStrLn stderr "Logs from your program will appear here"

  -- Uncomment the code below to pass the first stage stage 1
  let port = 6379 :: PortNumber
  putStrLn $ "Redis server listening on port " ++ show port
  withSocketsDo $ do
    lsock <- socket AF_INET Stream defaultProtocol
    setSocketOption lsock ReuseAddr 1
    bind lsock (SockAddrInet port (tupleToHostAddress (0, 0, 0, 0)))
    listen lsock 128
    forever do
      (conn, peer) <- accept lsock
      _ <- forkFinally (handleClient conn peer) (\_ -> close conn)
      pure ()
  where
    handleClient :: Socket -> SockAddr -> IO ()
    handleClient socket address = do
      putStrLn $ "successfully connected client: " ++ show address
      loop socket
      where
        loop :: Socket -> IO ()
        loop socket = do
          msg <- recv socket 1024
          case msg of
            Just _ -> do
              send socket "+PONG\r\n"
              loop socket
            Nothing -> return ()