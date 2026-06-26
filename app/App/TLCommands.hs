{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

{-# OPTIONS_GHC -Wno-missing-signatures #-}

module App.TLCommands where

import RIO
import qualified RIO.Text as T

import App.TLDict
import App.Commands
import GHC.TypeLits

newRegister :: Dict' '[] Command
newRegister = DNIL

register :: KnownSymbol s => Proxy s 
         -> (Text, Text, [Text] -> IO Text) 
         -> Dict' ss Command 
         -> Dict' (s ': ss) Command
register p (desc, us, act) = (::> ) . Val $ Command (T.pack $ symbolVal p) desc us act

registeredCommands' 
  = register (Proxy @"help") ("shows this help dialog", "help <command>", helpCmd)
  . register (Proxy @"echo") ("outputs back the same message", "echo [message]", echoCmd)
  . register (Proxy @"close") ("closes the current connection", "close", closeCmd)
  $ newRegister
