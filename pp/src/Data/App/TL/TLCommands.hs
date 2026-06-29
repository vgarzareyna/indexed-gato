{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

{-# OPTIONS_GHC -Wno-missing-signatures #-}

module Data.App.TL.TLCommands where

import RIO
import qualified RIO.Text as T

import Data.Kind.Dict
import Data.App.Command
import GHC.TypeLits


newRegistry :: Dict' '[] Command
newRegistry = DNIL

register :: KnownSymbol s => Proxy s 
         -> (Text, Text, [Text] -> CommandMonad Text) 
         -> Dict' ss Command 
         -> Dict' (s ': ss) Command
register p (desc, us, act) = (::> ) . Val $ Command (T.pack $ symbolVal p) desc us act


