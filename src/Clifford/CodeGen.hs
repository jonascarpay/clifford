module Clifford.CodeGen (extract, extractNonZero) where

import Clifford.Multivector

-- coeff :: (Num a) => MV σs a -> MV σs a -> a
-- coeff = cdot

extract :: (Num a, Functor f) => f (Multivector σs a) -> Multivector σs a -> f a
extract p mv = fmap (cdot mv) p

extractNonZero :: (Num a, Eq a, Functor f, Foldable f) => f (Multivector σs a) -> Multivector σs a -> Maybe (f a)
extractNonZero p mv =
  let e = extract p mv
   in if any (/= 0) e
        then Just e
        else Nothing
