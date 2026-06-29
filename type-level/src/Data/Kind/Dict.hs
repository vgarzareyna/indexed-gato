{-# LANGUAGE ScopedTypeVariables #-}
module Data.Kind.Dict where

import Data.Proxy
import Data.Kind
import GHC.TypeLits
import qualified Data.Map.Strict as M

data Dict' (s :: [Symbol]) a where 
  DNIL :: Dict' '[] a
  (::>) :: KnownSymbol s => KeyVal' s a -> Dict' ss a -> Dict' (s ': ss) a

data KeyVal' (s :: Symbol) (a :: Type) = Val a

infixr 7 ::>

class HasElem s k
instance HasElem s (s ': x)
instance {-# OVERLAPS #-} 
  HasElem s ss => HasElem s (x ': ss)


-- HasKey : Get element given a Key (`Proxy @(key :: Symbol)`)
class HasKey (s :: k0) (a :: Type) (t :: Type) | a -> t where 
  getValue :: a -> Proxy s -> t

instance HasKey s (Dict' (s ':  x) a) a where 
  getValue (Val val ::> _) _ = val
instance {-# OVERLAPS #-} 
  HasKey s (Dict' ss        a) a 
  => HasKey s (Dict' (x ': ss) a) a  where
  getValue (_ ::> rest) p = getValue rest p

-- IsDict' : Convert the Dict' into a M.Map (`Data.Map.Strict String a` from containers)
class IsDict' dict a | dict -> a where 
  getDict :: dict -> M.Map String a

instance IsDict' (Dict' '[] a) a where 
  getDict = const M.empty

instance (KnownSymbol s, IsDict' (Dict' ss a) a)
      => IsDict' (Dict' (s ': ss) a) a 
      where 
  getDict (Val x ::> rest) = M.insert (symbolVal (Proxy @s)) x $ getDict rest

-- Examples of the cool stuff you can do with this:
-- w :: Dict' ["hello", "world", "!"] Integer
-- w =   Val @"hello" 1 
--   ::> Val @"world" 2 
--   ::> Val @"!" 3 
--   ::> DNIL
--
-- f :: forall s l a. (HasKey s l a) => Proxy s -> l -> a
-- f p dict = getValue dict p
--
-- a = f (Proxy @"hello") w
--
-- g :: forall k dict a . (KnownSymbol k, HasKey k dict a, IsDict' dict a) => Proxy k -> dict -> a
-- g _p dict = (M.! symbolVal (Proxy @k)) $ getDict dict -- cant fail because it's equivalent to getValue _p dict
--
-- b = g (Proxy @"!") w
--
-- -- >>> a
-- -- >>> b
-- -- 1
-- -- 3


