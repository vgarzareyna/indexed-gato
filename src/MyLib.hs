module MyLib  where

import RIO
import Network.Socket
import qualified Control.Exception as E
import qualified Data.List.NonEmpty as NE
import Control.Concurrent (forkFinally)

data User where 
  User :: String -- Connection Id
       -> String -- Name
       -> User

data AppState where 
  AppState :: [User]
           -> AppState


data TCPServer where 
  TCPServer 
    :: Maybe HostName
    -> ServiceName
    -> (Socket -> IO ())
    -> TCPServer


runTCPServer :: TCPServer -> IO ()
runTCPServer (TCPServer mhost port server) = do
  addr <- resolve mhost port
  liftIO $ E.bracket (open addr) close $ \s -> do { loop s}
  where

  resolve :: Maybe HostName -> ServiceName -> IO AddrInfo
  resolve mhost' port' = let
      hints = defaultHints
        { addrFlags = [AI_PASSIVE]
        , addrSocketType = Stream
        }
      in do
        -- logInfo "Resolving client address"
        -- logDebug $ displayShow hints
        liftIO $ NE.head <$> getAddrInfo (Just hints) mhost' (Just port')

  open addr = E.bracketOnError (openSocket addr) (close) $ \sock -> do 
    setSocketOption sock ReuseAddr 1
    withFdSocket sock setCloseOnExecIfNeeded
    bind sock $ addrAddress addr
    listen sock 1024 
    pure sock

  loop :: Socket -> IO ()
  loop s = forever $ E.bracketOnError (accept s) (close . fst) 
      $ \(conn, _peer) -> void $ forkFinally (server conn) (const $ gracefulClose conn 5000)
  

