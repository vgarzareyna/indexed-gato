{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE NoStarIsType #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE FlexibleInstances #-}

module Main where

import RIO
import qualified RIO.ByteString as S

import Network.Socket
import Network.Socket.ByteString ( recv, sendAll )
import Prelude (putStrLn)

import MyLib
import App.Utils
import App.Commands

server :: TCPServer
server = TCPServer Nothing "5000" (\s -> start s >> serve s)
  where 
  start s = sendAll s "> "
  serve = \s -> do
    sockAddr <- getPeerName s
    msg <- recv s 1024
    putStrLn $ showMsg sockAddr msg
    unless (S.null msg) $ do 
      response <- parseCmd . clean $ msg
      sendAll s (response <> "\n> ")
      serve s


main :: IO ()
main = do 
  runTCPServer server
  -- serverSockAddr <- serverToSockAddr server
  -- clientThreadId <- forkIO $ client serverSockAddr

  pure ()

-- client :: SockAddr -> IO ()
-- client serverSock = do 
--   addr <- NE.head <$> getAddrInfo Nothing Nothing Nothing 
--   bracket (openSocket addr) close $ \s -> 
--     let
--       loopReceive = do 
--         msg <- recv s 1024
--         unless (S.null msg) $ do 
--           S.putStr $ msg
--     in do
--     sendAllTo s "hello!" serverSock
--     loopReceive
--
-- serverToSockAddr :: TCPServer -> IO SockAddr
-- serverToSockAddr (TCPServer mhn sn _) = do 
--   let x = maybe "127.0.0.1" id mhn
--   pure $ SockAddrInet 5000 (_ x)
