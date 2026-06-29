module Server.TCP where

import Network.Socket
import qualified Control.Exception as E
import qualified Data.List.NonEmpty as NE
import Control.Concurrent
import Control.Monad

data TCPServer where 
  TCPServer 
    :: Maybe HostName
    -> ServiceName
    -> (Socket -> IO ())
    -> TCPServer

runTCPServer :: TCPServer -> IO ()
runTCPServer (TCPServer mhost port server) = do
  addr6 <- resolve mhost port
  E.bracket (open addr6) close loop
  where
  -- resolve: get an address (AddrInfo) based on the given host (if any) and port 
  --          uses getaddrinfo(3)
  resolve :: Maybe HostName -> ServiceName -> IO (AddrInfo)
  resolve mhost' port' = let
      hints = defaultHints
        { addrFlags = [AI_PASSIVE] -- suitable for binding a socket that will accept connections
        , addrSocketType = Stream -- TCP connection
        , addrFamily = AF_INET6   -- Open IPV6 address
        }
      in NE.head <$> getAddrInfo (Just hints) mhost' (Just port')

  
  open addr = E.bracketOnError (openSocket addr) (close) $ \sock -> do 
    setSocketOption sock ReuseAddr 1
    withFdSocket sock setCloseOnExecIfNeeded
    bind sock $ addrAddress addr
    listen sock 1024 
    pure sock

  loop :: Socket -> IO ()
  loop s = forever $ E.bracketOnError (accept s) (close . fst) 
      $ \(conn, _peer) -> void $ forkFinally (server conn) (const $ gracefulClose conn 5000)
  

