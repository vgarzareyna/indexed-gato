{-# LANGUAGE DataKinds, TypeData #-}
{-# LANGUAGE TypeFamilies #-}

module Data.Kind.Nat where 

data Nat where 
  Zero :: Nat 
  Succ :: Nat -> Nat


data SNat (n :: Nat) where
  SZero :: SNat Zero
  SSucc :: SNat m -> SNat (Succ m)

-- TODO: Move to Data.Kind.Nat
type data Comparison = LT | EQ | GT

-- TODO: Move to Data.Kind.Nat
type family Compare (a :: Nat) (b :: Nat) :: Comparison where 
  Compare Zero Zero = EQ
  Compare (Succ _) Zero = GT
  Compare Zero (Succ _) = LT
  Compare (Succ n) (Succ m) = Compare n m

-- TODO: Move to Data.Kind.Nat
type (<) n m = Compare n m ~ LT
type (==) n m = Compare n m ~ EQ
type (>) n m = Compare n m ~ GT

-- TODO: Move to Data.Kind.Nat
type (<=) n m = Compare n (Succ m) ~ LT
type (>=) n m = Compare (Succ n) m ~ GT
