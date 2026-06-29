module App.Utils where

import RIO
import Data.List
import Network.Socket

import Prelude (showString)
import qualified RIO.Text as T
import qualified RIO.ByteString as S

showHA :: HostAddress -> String
showHA = (\(a,b,c,d) -> intercalate "." [show a, show b, show c, show d]) . hostAddressToTuple

showHA6 :: HostAddress6 -> String
showHA6 = (\(a,b,c,d,e,f,g,h) -> intercalate ":" [show a, show b, show c, show d, show e, show f, show g, show h]) . hostAddress6ToTuple

showSockAddr :: SockAddr -> String
showSockAddr = \sa -> case sa of 
      SockAddrInet  port   ha    -> showString (showHA ha)   . showString ":" $ show port
      SockAddrInet6 port _ ha6 _ -> showString "[" . showString (showHA6 ha6) . showString "]:" $ show port
      SockAddrUnix str        -> str

replaceZ :: Text -> Text -> Text
replaceZ a b = a <> T.drop (T.length a) b


showMsg :: SockAddr -> ByteString -> String
showMsg peerName = showString "Message from " . showString (showSockAddr peerName) . showString ":\n  " . show . clean 

clean :: ByteString -> ByteString
clean = id . S.dropWhileEnd (`elem` forbidden)
  where  
  forbidden = map (fromIntegral . fromEnum) ['\r', '\n', ' ']

