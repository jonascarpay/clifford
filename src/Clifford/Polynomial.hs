{-# LANGUAGE DerivingStrategies #-}

module Clifford.Polynomial (Polynomial, pvar, pevaluate, plist) where

import Clifford.Algebra (Algebra (..))
import Data.Map (Map)
import Data.Map qualified as Map
import Data.String (IsString (..))
import Linear (Additive (..))

-- A (potentially empty) product of positive powers of variables, e.g. x^2 y^5
newtype Monomial var = Monomial (Map var Int)
  deriving newtype (Eq, Ord)

instance (Ord var) => Semigroup (Monomial var) where
  Monomial a <> Monomial b = Monomial $ Map.unionWith (+) a b

instance (Ord var) => Monoid (Monomial var) where
  mempty = Monomial Map.empty

ppVar :: var -> Monomial var
ppVar v = Monomial $ Map.singleton v 1

-- A linear combination of monomials
newtype Polynomial var coeff = Poly (Map (Monomial var) coeff)
  deriving stock (Eq, Functor, Foldable, Traversable)

pvar :: (Num coeff) => var -> Polynomial var coeff
pvar v = Poly $ Map.singleton (ppVar v) 1

pevaluate :: forall var coeff. (Num coeff) => (var -> Int -> coeff) -> Polynomial var coeff -> coeff
pevaluate fExp (Poly a) = sum . fmap (\(pp, c) -> evalPP pp * c) $ Map.toList a
  where
    evalPP :: Monomial var -> coeff
    evalPP (Monomial pp) = product . fmap (uncurry fExp) $ Map.toList pp

plist :: Polynomial var coeff -> [(coeff, [(var, Int)])]
plist (Poly a) = (\(Monomial pp, coeff) -> (coeff, Map.toList pp)) <$> Map.toList a

mkPoly :: (Eq coeff, Num coeff) => Map (Monomial var) coeff -> Polynomial var coeff
mkPoly = reduce . Poly

reduce :: (Eq coeff, Num coeff) => Polynomial var coeff -> Polynomial var coeff
reduce (Poly a) = Poly $ Map.filter (/= 0) a

instance (Ord var) => Additive (Polynomial var) where
  zero = Poly Map.empty
  liftU2 f (Poly a) (Poly b) = Poly $ Map.unionWith f a b
  liftI2 f (Poly a) (Poly b) = Poly $ Map.intersectionWith f a b

instance (Ord var) => Algebra (Polynomial var) where
  unital = Poly . Map.singleton mempty
  mult (Poly a) (Poly b) = Poly . Map.fromListWith (+) $ do
    (pp1, c1) <- Map.toList a
    (pp2, c2) <- Map.toList b
    return (pp1 <> pp2, c1 * c2)

instance (Num coeff, IsString var) => IsString (Polynomial var coeff) where
  fromString = pvar . fromString

instance (Eq coeff, Ord var, Num coeff) => Num (Polynomial var coeff) where
  Poly a + Poly b = mkPoly (Map.unionWith (+) a b)
  a * b = reduce $ mult a b
  negate = fmap negate
  fromInteger = reduce . unital . fromInteger
  abs = error "not implemented"
  signum = error "not implemented"
