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
import App.Types.TLDict

registeredCommands' 
  = register (Proxy @"help")  ("shows this help dialog",        "help <command>", helpCmd )
  . register (Proxy @"echo")  ("outputs back the same message", "echo [message]", echoCmd )
  . register (Proxy @"close") ("closes the current connection", "close",          closeCmd)
  $ newRegister

registeredCommands :: Map String Command
registeredCommands = getDict registeredCommands'

-- TODO: Upgrade to type-level list/dict
-- registeredCommands :: M.Map Text Command
-- registeredCommands = M.fromList $ 
--   [ ("help" , Command "help"  "shows this help dialog"        "help <command>" helpCmd )
--   , ("echo" , Command "echo"  "outputs back the same message" "echo [message]" echoCmd )
--   , ("close", Command "close" "closes the current connection" "close"          closeCmd)
--   ]


-- CLOSE
closeCmd :: [Text] -> IO Text
closeCmd [] = exitSuccess
closeCmd _  = pure $ "Too many arguments.\n\nUsage: " 
            <> (usage $ getValue registeredCommands' (Proxy @"close"))

-- ECHO
echoCmd :: [Text] -> IO Text 
echoCmd = pure . T.unwords

-- HELP
helpCmd :: [Text] -> IO Text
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
helpCmd _   = pure $ "Too many arguments.\n\nUsage: " 
            <> (usage $ getValue registeredCommands' (Proxy @"help"))


parseCmd :: (MonadIO m, MonadFail m) => S.ByteString -> m S.ByteString
parseCmd = fmap encodeUtf8 . fromEitherIO 
         . traverse aux . fmap (map T.unpack . T.words . T.strip) .  T.decodeUtf8'
  where 
  aux (cmd:rest) = case registeredCommands M.!? cmd of 
    Just cmd' -> action cmd' (map T.pack rest)
    Nothing   -> aux []
  aux _ = pure "Unrecognized command. Try `help`."
