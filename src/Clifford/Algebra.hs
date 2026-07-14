module Clifford.Algebra (Algebra (..)) where

import Linear (Additive)

class (Additive f) => Algebra f where
  unital :: (Num a) => a -> f a
  mult :: (Num a) => f a -> f a -> f a
