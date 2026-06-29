module App.Types.Command where

import RIO

data Command 
  = Command 
  { name :: Text 
  , description :: Text 
  , usage :: Text
  , action :: [Text] -> IO Text
  }

