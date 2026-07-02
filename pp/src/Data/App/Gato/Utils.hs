module Data.App.Gato.Utils where

import RIO
import Prelude (ShowS, showChar, showString)
import Data.Kind.Vec
import Data.Kind.Nat

showGato :: Vec Three (Vec Three Char) -> String
showGato (a :> b :> c :> VNil) 
  = showLine a 
  . showString "\n---|---|---"
  . showLine b 
  . showString "\n---|---|---"
  . showLine c 
  $ ""
  where
  showLine :: Vec Three Char -> ShowS
  showLine (a1 :> a2 :> a3 :> VNil) 
    = showChar ' ' 
    . showChar a1 . showString " | "
    . showChar a2 . showString " | "
    . showChar a3 
    . showChar ' '


type family Plus3 (n :: Nat) :: Nat where 
  Plus3 n = Succ (Succ (Succ n))


-- TODO: Does this work? or should the family return Nat -> Nat instead?
type family NatSum (a :: Nat) (b :: Nat) :: Nat where 
  NatSum Zero     b = b
  NatSum (Succ n) b = Succ (NatSum n b)

-- TODO: redefine in terms of sum?
-- TEST: Verify this implementation works
type family Mod3 (a :: Nat) :: Nat where 
  Mod3 (Succ (Succ (Succ n))) = n 
  Mod3 m = m
