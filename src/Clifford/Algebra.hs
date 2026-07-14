module Clifford.Algebra
  ( Algebra (..),
    CliffordAlgebra (..),
  )
where

import Linear (Additive)

class (Additive f) => Algebra f where
  unital :: (Num a) => a -> f a
  mult :: (Num a) => f a -> f a -> f a

class (Algebra f) => CliffordAlgebra f where
  basis :: (Num a) => [f a]
  lcontr :: (Num a) => f a -> f a -> f a
  rcontr :: (Num a) => f a -> f a -> f a
