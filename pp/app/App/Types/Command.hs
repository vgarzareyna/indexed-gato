module App.Types.Command where

import RIO
import RIO.State

data CommandState = CommandState
type CommandMonad = StateT CommandState IO

data Command
  = Command
  { name :: Text
  , description :: Text
  , usage :: Text
  , action :: [Text] -> CommandMonad Text
  } 

