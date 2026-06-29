{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

{-# OPTIONS_GHC -Wno-missing-signatures #-}

module App.Types.TLCommands where

import RIO
import qualified RIO.Text as T

import Data.Kind.Dict
import App.Types.Command
import GHC.TypeLits


newRegistry :: Dict' '[] Command
newRegistry = DNIL

register :: KnownSymbol s => Proxy s 
         -> (Text, Text, [Text] -> CommandMonad Text) 
         -> Dict' ss Command 
         -> Dict' (s ': ss) Command
register p (desc, us, act) = (::> ) . Val $ Command (T.pack $ symbolVal p) desc us act


