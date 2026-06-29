{-# LANGUAGE OverloadedStrings #-}

module Main where

import RIO
import qualified RIO.ByteString as S

import Network.Socket
import Network.Socket.ByteString (recv, sendAll)
import Prelude (putStrLn, showString)

import Server.TCP
import App.Utils
import App.Commands
import RIO.State
import App.Types.Command

server :: TCPServer
server = TCPServer Nothing "2323" (\s -> do 
  start s
  evalStateT (serve s) CommandState)

  where 
  start :: Socket -> IO ()
  start s = do 
    peer <- getPeerName s
    putStrLn $ showString "Connection initiated by " $ showSockAddr peer
    sendAll s "> "
  serve :: Socket -> CommandMonad ()
  serve = \s -> do
    sockAddr <- liftIO $ getPeerName s
    msg      <- liftIO $ recv s 1024
    liftIO $ putStrLn $ showMsg sockAddr msg
    unless (S.null msg) $ do 
      response <- parseCmd . clean $ msg
      liftIO $ sendAll s (response <> "\n> ")
      serve s


main :: IO ()
main = do 
  putStrLn "Starting server."
  runTCPServer server
  pure ()

