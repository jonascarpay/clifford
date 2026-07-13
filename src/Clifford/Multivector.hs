{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE StrictData #-}

module Clifford.Multivector
  ( Multivector (..),
    MV,
    Scalar,
  )
where

import Clifford.Signature (Signature (..))
import Linear.Vector (Additive (..))

-- | A multivector in a Clifford algebra of a given 'Signature'.
data Multivector σs a where
  -- | A scalar
  Scalar :: a -> Multivector SNil a
  -- | A multivector of the form a + e b
  -- This follows the shape of Data.Complex, but putting the basis vector in front keeps them sorted in signature order.
  (:+) ::
    Multivector σs a ->
    Multivector σs a ->
    Multivector (σ :* σs) a

type Scalar = Multivector SNil

-- Internal alias for 'Multivector'.
type MV = Multivector

infixr 6 :+

deriving stock instance Functor (Multivector σs)

deriving stock instance Foldable (Multivector σs)

deriving stock instance Traversable (Multivector σs)

deriving stock instance (Show a) => Show (Multivector σs a)

-- Applicative --

instance Applicative Scalar where
  pure = Scalar
  Scalar f <*> Scalar a = Scalar (f a)
  liftA2 = liftMV2

instance (Applicative (MV σs)) => Applicative (MV (σ :* σs)) where
  pure a = pure a :+ pure a
  (a :+ b) <*> (c :+ d) = (a <*> c) :+ (b <*> d)
  liftA2 = liftMV2

liftMV2 :: forall σs a b c. (a -> b -> c) -> MV σs a -> MV σs b -> MV σs c
liftMV2 f = go
  where
    go :: forall σs'. MV σs' a -> MV σs' b -> MV σs' c
    go (Scalar a) (Scalar b) = Scalar (f a b)
    go (a :+ b) (c :+ d) = go a c :+ go b d

-- Additive (linear) --

instance Additive Scalar where
  zero = Scalar 0
  liftI2 = liftMV2
  liftU2 = liftMV2

instance (Additive (MV σs)) => Additive (MV (σ :* σs)) where
  zero = zero :+ zero
  liftI2 = liftMV2
  liftU2 = liftMV2
