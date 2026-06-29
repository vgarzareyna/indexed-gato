{-# LANGUAGE TypeApplications #-}
{-# OPTIONS_GHC -Wno-missing-signatures #-}
module App.Commands where

import RIO
import qualified RIO.Text as T
import qualified RIO.Map  as M
import qualified RIO.ByteString as S

import App.Utils
import App.Types.Command
import App.Types.TLCommands
import Data.Kind.Dict

registeredCommands' 
  = register (Proxy @"help" ) ("shows this help dialog",        "help <command>", helpCmd )
  . register (Proxy @"echo" ) ("outputs back the same message", "echo [message]", echoCmd )
  . register (Proxy @"close") ("closes the current connection", "close",          closeCmd)
  $ newRegistry

registeredCommands :: Map String Command
registeredCommands = getDict registeredCommands'

usageError p = "Usage: " <> (usage $ getValue registeredCommands' p)
tooManyArguments p = "Too many arguments.\n\n" <> usageError p

-- CLOSE
closeCmd :: [Text] -> CommandMonad Text
closeCmd [] = exitSuccess
closeCmd _  = pure $ tooManyArguments $ (Proxy @"close")

-- ECHO
echoCmd :: [Text] -> CommandMonad Text 
echoCmd = pure . T.unwords

-- HELP
helpCmd :: [Text] -> CommandMonad Text
helpCmd []  = pure . T.unlines $ 
            [ replaceZ (usage cmd) (T.replicate 30 " ") <> (description cmd) | cmd <- M.elems registeredCommands ]
helpCmd [a] = let cmd = registeredCommands M.!? (T.unpack a)
              in case cmd of 
                Nothing  -> ("Command not found.\n\n" <>) <$> helpCmd []
                Just cmd' -> pure . T.unlines 
                           $ ["Name: " <> name cmd'
                             , ""
                             ,  description cmd'
                             , ""
                             , "Usage: " <> usage cmd'
                             ]
helpCmd _   = pure $ tooManyArguments (Proxy @"help")


parseCmd :: S.ByteString -> CommandMonad S.ByteString
parseCmd = fmap encodeUtf8 . fromEitherM 
         . traverse aux . fmap (map T.unpack . T.words . T.strip) .  T.decodeUtf8'
  where 
  aux (cmd:rest) = case registeredCommands M.!? cmd of 
    Just cmd' -> action cmd' (map T.pack rest)
    Nothing   -> aux []
  aux _ = pure "Unrecognized command. Try `help`."
