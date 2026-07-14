{-# LANGUAGE DerivingStrategies #-}

module Clifford.Polynomial (Polynomial, pvar, pevaluate, plist) where

import Clifford.Algebra (Algebra (..))
import Clifford.Util (toSuper)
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

instance (Show var) => Show (Monomial var) where
  showsPrec d (Monomial vars) = case Map.toList vars of
    [] -> showString "1"
    [factor] -> showFactor d factor
    factors -> showParen (d > 7) $ joinS (showChar ' ') (fmap (showFactor 8) factors)

showFactor :: (Show var) => Int -> (var, Int) -> ShowS
showFactor d (var, 1) = showsPrec d var
showFactor d (var, pow) =
  showParen (d > 8) $ showsPrec 9 var . showString (fmap toSuper (show pow))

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

instance (Show var, Show coeff) => Show (Polynomial var coeff) where
  showsPrec d (Poly terms) = case Map.toList terms of
    [] -> showString "0"
    [term] -> showTerm d term
    ts -> showParen (d > 6) $ joinS (showString " + ") (fmap (showTerm 7) ts)

showTerm :: (Show var, Show coeff) => Int -> (Monomial var, coeff) -> ShowS
showTerm d (Monomial vars, coeff)
  | Map.null vars = showsPrec d coeff
  | otherwise = showParen (d > 7) $ showsPrec 7 coeff . showChar ' ' . showsPrec 7 (Monomial vars)

-- Join a non-empty list of 'ShowS' with a separator.
joinS :: ShowS -> [ShowS] -> ShowS
joinS sep = foldr1 (\x y -> x . sep . y)
