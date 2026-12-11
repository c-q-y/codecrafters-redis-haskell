{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-unused-top-binds #-}

module Main (main) where

import Control.Concurrent (MVar, forkFinally, modifyMVar_, newMVar, readMVar)
import Control.Monad (forever)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as B8
import Data.Char (toUpper)
import Data.Map (Map)
import qualified Data.Map.Strict as M
import Network.Simple.TCP (recv, send)
import Network.Socket
  ( Family (AF_INET),
    PortNumber,
    SockAddr (SockAddrInet),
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

type Store = Map ByteString ByteString

data ParseResult a
  = NeedMore
  | Bad ByteString
  | Ok a ByteString
  deriving (Show, Eq)

parseBulk :: ByteString -> ParseResult ByteString
parseBulk bs = case B8.uncons bs of
  Just ('$', rest) ->
    case line rest of
      Nothing -> NeedMore
      Just (lenStr, r1) ->
        case B8.readInt lenStr of
          Nothing -> Bad "bad bulk length"
          Just (n, trailing)
            | not (B.null trailing) -> Bad "trailing bytes after length"
            | n < 0 -> Bad "null bulk not allowed in a command"
            | B.length r1 < n + 2 -> NeedMore
            | otherwise ->
                let (payload, after) = B.splitAt n r1
                 in if B.take 2 after == "\r\n"
                      then Ok payload (B.drop 2 after)
                      else Bad "missing CRLF after bulk payload"
  _ -> Bad "expected bulk string"

parseCommand :: ByteString -> ParseResult [ByteString]
parseCommand bs = case B8.uncons bs of
  Nothing -> NeedMore
  Just ('*', rest) ->
    case line rest of
      Nothing -> NeedMore
      Just (countStr, r1) ->
        case B8.readInt countStr of
          Nothing -> Bad "bad array length"
          Just (n, trailing)
            | not (B.null trailing) -> Bad "trailing bytes after array length"
            | n < 0 -> Bad "null array not allowed in a command"
            | otherwise -> parseN n r1 []
  Just _ -> Bad "expected array"

parseN :: Int -> ByteString -> [ByteString] -> ParseResult [ByteString]
parseN 0 rest acc = Ok (reverse acc) rest
parseN n rest acc =
  case parseBulk rest of
    NeedMore -> NeedMore
    Bad e -> Bad e
    Ok v rest' -> parseN (n - 1) rest' (v : acc)

encodeError :: ByteString -> ByteString
encodeError err = "-ERR " <> err <> "\r\n"

encodeBulk :: ByteString -> ByteString
encodeBulk b = "$" <> B8.pack (show $ B.length b) <> "\r\n" <> b <> "\r\n"

line :: ByteString -> Maybe (ByteString, ByteString)
line bs =
  let (h, t) = B.breakSubstring "\r\n" bs
   in if B.null t then Nothing else Just (h, B.drop 2 t)

handle :: MVar Store -> [ByteString] -> IO ByteString
handle mv [name, arg]
  | B8.map toUpper name == "ECHO" = pure $ encodeBulk arg
  | B8.map toUpper name == "GET" = do
      store <- readMVar mv
      let v = M.lookup arg store
      case v of
        Nothing -> pure "$-1\r\n"
        Just v -> pure $ encodeBulk v
handle mv [name, arg1, arg2]
  | B8.map toUpper name == "SET" = do
      modifyMVar_ mv (return . M.insert arg1 arg2)
      return "+OK\r\n"
handle mv [name]
  | B8.map toUpper name == "PING" = pure "+PONG\r\n"
handle _ _ = pure $ encodeError "ERR wrong number of arguments"

clientLoop :: MVar Store -> Socket -> IO ()
clientLoop mv sock = readMore B.empty
  where
    readMore :: ByteString -> IO ()
    readMore buf = do
      m <- recv sock 1024
      case m of
        Nothing -> pure ()
        Just chunck -> drain mv (buf <> chunck)

    drain :: MVar Store -> ByteString -> IO ()
    drain mv buf = case parseCommand buf of
      NeedMore -> readMore buf
      Bad err -> send sock (encodeError err)
      Ok cmd rest -> do
        res <- handle mv cmd
        send sock res
        drain mv rest

handleClient :: MVar Store -> Socket -> SockAddr -> IO ()
handleClient mv socket address = do
  putStrLn $ "successfully connected client: " ++ show address
  clientLoop mv socket

main :: IO ()
main = do
  -- Disable output buffering
  hSetBuffering stdout NoBuffering
  hSetBuffering stderr NoBuffering

  -- You can use print statements as follows for debugging, they'll be visible when running tests.
  hPutStrLn stderr "Logs from your program will appear here"

  let port = 6379 :: PortNumber
  putStrLn $ "Redis server listening on port " ++ show port
  withSocketsDo $ do
    lsock <- socket AF_INET Stream defaultProtocol
    setSocketOption lsock ReuseAddr 1
    bind lsock (SockAddrInet port (tupleToHostAddress (0, 0, 0, 0)))
    listen lsock 128
    let initialStore = M.empty :: Store
    mv <- newMVar initialStore
    forever do
      (conn, peer) <- accept lsock
      _ <- forkFinally (handleClient mv conn peer) (\_ -> close conn)
      pure ()
