{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-unused-top-binds #-}

module Main (main) where

import Network.Simple.TCP (HostPreference (HostAny), closeSock, recv, send, serve)
import Network.Socket (Socket)
import System.IO (BufferMode (NoBuffering), hPutStrLn, hSetBuffering, stderr, stdout)

main :: IO ()
main = do
  -- Disable output buffering
  hSetBuffering stdout NoBuffering
  hSetBuffering stderr NoBuffering

  -- You can use print statements as follows for debugging, they'll be visible when running tests.
  hPutStrLn stderr "Logs from your program will appear here"

  -- Uncomment the code below to pass the first stage stage 1
  let port = "6379"
  putStrLn $ "Redis server listening on port " ++ port
  serve HostAny port $ \(socket, address) -> do
    putStrLn $ "successfully connected client: " ++ show address
    handleClient socket
  where
    handleClient :: Socket -> IO ()
    handleClient socket = do
      msg <- recv socket 1024
      case msg of
        Just _ -> do
          send socket "+PONG\r\n"
          handleClient socket
        Nothing -> return ()