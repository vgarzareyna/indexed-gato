{-# LANGUAGE TypeData #-}
module Data.App.Gato.Game where

import RIO
import Data.Kind.Vec 
import Data.App.Gato.Types
import Data.Kind.Nat

checkLine :: Vec Three GatoToken -> Maybe GatoPlayer
checkLine (a :> b :> c :> VNil) = case (a,b,c) of
  (Player PlayerX, Player PlayerX, Player PlayerX) -> Just PlayerX
  (Player PlayerO, Player PlayerO, Player PlayerO) -> Just PlayerO
  _                                                -> Nothing

(.:) :: (b -> c) -> (a1 -> a2 -> b) -> a1 -> a2 -> c
(.:) = (.).(.)

checkRow :: (n < Three) => SNat n -> Board -> Maybe GatoPlayer
checkRow = checkLine .: getRow

checkCol :: (n < Three) => SNat n -> Board -> Maybe GatoPlayer
checkCol = checkLine .: getCol

checkDiag1, checkDiag2 :: Board -> Maybe GatoPlayer
checkDiag1 = checkLine . getDiag1 
checkDiag2 = checkLine . getDiag2 

checkDiag :: Board -> Bool
checkDiag board = (||) (isJust $ checkDiag1 board) (isJust $ checkDiag2 board)

