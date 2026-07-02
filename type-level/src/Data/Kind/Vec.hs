{-# LANGUAGE TypeFamilies #-} 
-- {-# LANGUAGE NoDataKinds #-} -- TODO: Is this really what I want? 
                                -- needed to disable it to use Zero / Etc type-level constructors
{-# LANGUAGE StandaloneDeriving #-}
{-# OPTIONS_GHC -Wno-missing-signatures #-}

module Data.Kind.Vec where 

import Lens.Micro

import Data.Kind 
import Data.Kind.Nat

data Vec (n :: Nat) (a :: Type) :: Type where 
  VNil :: Vec Zero a
  (:>) :: a -> Vec n a -> Vec (Succ n) a

deriving instance Show a => Show (Vec n a)

infixr 5 :>

newVec :: Vec Zero a
newVec = VNil

newSing :: a -> Vec One a
newSing a = a :> VNil

replicateV :: SNat n -> a -> Vec n a
replicateV SZero _ = VNil
replicateV (SSucc m) a = a :> replicateV m a

type One   = Succ Zero
type Two   = Succ One
type Three = Succ Two 

zero  = SZero
one   = SSucc zero
two   = SSucc one
three = SSucc two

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
    = showChar ' ' . showChar a1 . showChar ' '
    . showChar '|'
    . showChar ' ' . showChar a2 . showChar ' '
    . showChar '|'
    . showChar ' ' . showChar a3 . showChar ' '

type family VLength (t :: Type) :: Nat where
  VLength (Vec Zero a)     = Zero
  VLength (Vec (Succ n) a) = Succ (VLength (Vec n a))

vlength :: Vec n a -> SNat (VLength (Vec n a))
vlength VNil      = zero
vlength (_ :> vs) = SSucc (vlength vs)

vZipWith :: (a -> b -> c) -> Vec n a -> Vec n b -> Vec n c
vZipWith _ VNil VNil = VNil
vZipWith f (a :> as) (b :> bs) = f a b :> vZipWith f as bs

instance Functor (Vec n) where
  fmap _ VNil = VNil
  fmap f (a :> as) = (f a :> fmap f as)

vViewElem :: (n < m) => SNat n -> Vec m a -> a
vViewElem SZero (a :> _) = a
vViewElem (SSucc n) (_ :> rest) = vViewElem n rest

vSetElem :: (n < m) => SNat n -> Vec m a -> a -> Vec m a
vSetElem SZero (_ :> as) a' = a' :> as
vSetElem (SSucc n) (a :> as) a' = a :> vSetElem n as a'

vecLens :: (r < n) => SNat r -> Lens' (Vec n a) a
vecLens r = lens (vViewElem r) (vSetElem r)

-- TODO: vCount :: SNat (Succ n) -> Vec n (Nat?) 
-- Requires Nat to exist at type- and term-levels, instead of just at type-level (as implemented right now)
-- Note: this can't be implemented with return type Vec n (SNat _) since the type of SNat changes with the number itself

instance Foldable (Vec n) where
  foldr _ z VNil = z
  foldr f z (a :> rest) = f a (foldr f z rest)



