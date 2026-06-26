{-# LANGUAGE DataKinds, TypeOperators, TypeApplications #-}
{-# OPTIONS_GHC -Wno-missing-signatures #-}

module App.TLDict where

import RIO

import Data.Kind
import GHC.TypeLits

-- import App.Commands

data List' (a :: k) where
  NIL :: List' []  
  (:>) :: a -> List' as -> List' (s ': as)

data Dict' (s :: [Symbol]) a where 
  DNIL :: Dict' '[] a
  (::>) :: KeyVal' s a -> Dict' ss a -> Dict' (s ': ss) a

data KeyVal' (s :: Symbol) (a :: Type) = Val a

infixr 7 :> 
infixr 7 ::>

class HasElem s k
instance HasElem s (s ': x)
instance {-# OVERLAPS #-} 
  HasElem s ss 
  => HasElem s (x ': ss)

class HasKey (s :: k0) (a :: Type) (t :: Type) | a -> t where 
  getValue :: a -> Proxy s -> t

instance HasKey s (Dict' (s ':  x) a) a where 
  getValue (Val val ::> _) _ = val
instance {-# OVERLAPS #-} 
  HasKey s (Dict' ss        a) a 
  => HasKey s (Dict' (x ': ss) a) a  where
  getValue (_ ::> rest) p = getValue rest p

w :: Dict' ["hello", "world", "!"] Integer
w =   Val @"hello" 1 
  ::> Val @"world" 2 
  ::> Val @"!" 1 
  ::> DNIL

f :: forall s l a. (HasKey s l a) => Proxy s -> l -> a
f p l = getValue l p

a = f (Proxy @"hello") w


