{-# LANGUAGE TypeData #-}
module Data.App.Gato.Types where

import RIO
import Data.List.NonEmpty qualified as NE

import Data.Kind.Vec
import Data.Kind.Nat

import Data.App.Gato.Utils

data GatoPlayer = PlayerX | PlayerO
data GatoToken = Empty | Player GatoPlayer


instance Show GatoPlayer where 
  show PlayerX = "X"
  show PlayerO = "O"

instance Show GatoToken where 
  show Empty      = " "
  show (Player p) = show p

tokenToChar :: GatoToken -> Char
tokenToChar 
  = NE.head 
  . NE.fromList 
  . show @GatoToken

gameStart :: Board
gameStart = replicateV three (replicateV three Empty)

playerMove :: (r < Three, c < Three) => SNat r -> SNat c -> GatoPlayer -> Board -> Board
playerMove r c p b = set (boardLens r c) (Player p) b

-- data MyDir = MyUp | MyDown | MyLeft | MyRight

data Cursor r c 
  = Cursor 
  { x :: (SNat c)
  , y :: (SNat r)
  }

cursorLensX :: Lens (Cursor r c) (Cursor r c') (SNat c) (SNat c')
cursorLensX = lens (\c -> x c) (\c a -> c {x = a})

cursorLensY :: Lens (Cursor r c) (Cursor r' c) (SNat r) (SNat r')
cursorLensY = lens (\c -> y c) (\c a -> c {y = a})

mod3 :: SNat n -> SNat (Mod3 n)
mod3 SZero = SZero
mod3 (SSucc SZero) = (SSucc SZero)
mod3 (SSucc (SSucc SZero)) = (SSucc (SSucc SZero))
mod3 (SSucc (SSucc (SSucc n))) = n

type family (+) (a :: Nat) (b :: Nat) :: Nat where
  Zero + b = b
  (Succ a) + b = Succ (a + b)

type Four = Succ Three
type Five = Succ Four

-- >>> :kind! Two + Three == Five
-- Two + Three == Five :: Constraint
-- = EQ ~ EQ

cursorDown  :: (r' ~ Mod3 (Succ r), c < Three) => Cursor r c -> Cursor r' c
cursorDown  = over cursorLensY (mod3 . SSucc)

cursorRight :: (c' ~ Mod3 (Succ c)) => Cursor r c -> Cursor r (Mod3 (Succ c)) 
cursorRight = over cursorLensX (mod3 . SSucc)

-- >>> :kind! Mod3 (Zero) < Three
-- >>> :kind! Mod3 (Succ Zero) < Three
-- >>> :kind! Mod3 (Succ (Succ Zero)) < Three
-- >>> :kind! Mod3 (Succ (Succ (Succ Zero))) < Three
-- Mod3 (Zero) < Three :: Constraint
-- = LT ~ LT
-- Mod3 (Succ Zero) < Three :: Constraint
-- = LT ~ LT
-- Mod3 (Succ (Succ Zero)) < Three :: Constraint
-- = LT ~ LT
-- Mod3 (Succ (Succ (Succ Zero))) < Three :: Constraint
-- = LT ~ LT
-- TODO: Define cursorUp and cursorLeft

-- WARN: My attempt at a safe Gato was again frustrated by the fact 
-- that Haskell doesn't yet have Dependent types :(


type Board = Vec Three Line
type Line  = Vec Three GatoToken

getRow :: (n < Three) => SNat n -> Board -> Line
getRow = vViewElem

getCol :: (n < Three) => SNat n -> Board -> Line
getCol = fmap . vViewElem

boardLens :: (r < Three, c < Three) => SNat c -> SNat r -> Lens' Board GatoToken
boardLens r c = vecLens c . vecLens r


viewElem :: (n1 < Three, n2 < Three) => SNat n1 -> SNat n2 -> Board -> GatoToken
viewElem r c = view (boardLens r c) 

-- TODO: Move to type
getDiag1, getDiag2 :: Board -> Line
getDiag1 board = viewElem zero zero board :> viewElem one one board :> viewElem two two board :> VNil
getDiag2 board = viewElem zero two board :> viewElem one one board :> viewElem two zero board :> VNil

